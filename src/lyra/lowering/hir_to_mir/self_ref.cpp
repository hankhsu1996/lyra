#include "lyra/lowering/hir_to_mir/self_ref.hpp"

#include <cstdint>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/class_decl.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/structural_hops.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/class_definition.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/object_lifetime.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

auto MakeSelfRefExpr(const WalkFrame& frame) -> mir::Expr {
  // The receiver is an ordinary binding: resolve it as the body-local carrier
  // for the receiver origin -- a parameter in a directly-invoked body; in a
  // closure, a captured field, or, for an object that lives while referenced,
  // a local holding the address taken from the share of it the closure
  // captures -- then named through the uniform binding path, which types it
  // as the binding was declared: the enclosing object's borrowed pointer.
  const BodyBindingRef self = frame.bindings->EnsureCarrier(ReceiverOrigin{});
  return frame.bindings->MakeBindingPlace(self, frame.Builder());
}

auto BuildObjectDeref(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId reaches)
    -> mir::ExprId {
  // `*&x` is `x`: an object whose address was just taken to reach it is that
  // object, so the round trip is not stated.
  if (const auto* address =
          std::get_if<mir::AddressOfExpr>(&block.Get(reaches).data)) {
    return address->operand;
  }
  const mir::TypeId object =
      mir::ObjectReachedThrough(unit.types, block.Get(reaches).type);
  return block.Deref(unit.types, reaches, object);
}

auto BuildOwnFieldExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const WalkFrame& frame, mir::ClassFieldTarget field, mir::TypeId type)
    -> mir::ExprId {
  const mir::ExprId self = block.Add(MakeSelfRefExpr(frame));
  return block.Add(
      mir::MakeFieldAccessExpr(
          BuildObjectDeref(unit, block, self), field, type));
}

auto BuildOwnCallExpr(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::CallableId callable, std::vector<mir::ExprId> arguments,
    mir::TypeId result) -> mir::ExprId {
  mir::Builder block = frame.Builder();
  const mir::ExprId self = block.Add(MakeSelfRefExpr(frame));
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{
              .target = mir::CallableTarget{.callable = callable},
              .receiver = BuildObjectDeref(unit, block, self)},
          std::move(arguments), result));
}

auto BuildOwnSuppliedPositions(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const mir::SuppliedPositions& supplied) -> mir::ExprId {
  if (frame.current_class.id != supplied.member.owner) {
    throw InternalError(
        "hir_to_mir: text supplied to the definition from outside it is "
        "lowered in a body of no object of the unit's own scope -- please "
        "report this as a bug");
  }
  mir::Builder block = frame.Builder();
  return block.Read(BuildOwnFieldExpr(
      unit, block, frame, supplied.member,
      mir::SuppliedPositionsPointerType(unit.types, supplied.pieces.size())));
}

auto BuildSourceLocationIn(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    source::SpanId piece) -> mir::ExprId {
  mir::Builder block = frame.Builder();
  return mir::BuildSourceLocation(
      unit, piece,
      [&] {
        return BuildOwnSuppliedPositions(unit, frame, *unit.supplied_positions);
      },
      block);
}

auto BuildObjectPointer(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId reaches)
    -> mir::ExprId {
  const mir::ExprId object = BuildObjectDeref(unit, block, reaches);
  return block.Add(
      mir::MakeAddressOfExpr(
          object, unit.types.Intern(
                      mir::Type{mir::PointerType{
                          .pointee = block.Get(object).type,
                          .ownership = mir::PointerOwnership::kBorrowed,
                          .mutability = support::Mutability::kMutable}})));
}

auto ObjectAs(mir::Builder block, mir::ExprId object, mir::TypeId pointer)
    -> mir::ExprId {
  // A pointer named where it is held is read: what is cast is its value.
  if (mir::IsPlace(block.Get(object).data)) {
    object = block.Read(object);
  }
  if (block.Get(object).type == pointer) return object;
  return block.Add(
      mir::Expr{.data = mir::CastExpr{.operand = object}, .type = pointer});
}

namespace {

// Declares a share of the object the body runs on, made where the body begins,
// which keeps the object alive for as long as the body runs. Whoever called a
// method may let go of the object before the method is done -- a task can
// wait, and a function can drop the last handle itself -- yet the object stays
// while a body runs on it (LRM 8.29). A constructor's object is held by the
// process creating it from its first moment (LRM 8.29), so the share is one a
// constructor can take too.
void HoldReceiverShare(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::LocalId receiver, mir::TypeId self_pointer_type) {
  mir::Builder body = frame.Builder();
  const mir::TypeId share_type = unit.types.Intern(
      mir::Type{mir::ManagedRefType{
          .pointee =
              mir::ObjectReachedThrough(unit.types, self_pointer_type)}});
  const mir::LocalId share =
      frame.bindings->Declare(ReceiverShareOrigin{}, share_type);
  body.AppendStmt(
      mir::LocalDeclStmt{
          .target = share,
          .init = body.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = support::BuiltinFn::kSelfHandle},
                  {body.ReadLocal(receiver, self_pointer_type)}, share_type))});
}

// Writes the instance the body recording it in a new object of a covergroup's
// class is handed, of the type `instance`, into `member`, which the object
// records it in.
void RecordDeclaringInstance(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::TypeId instance, mir::FieldId member) {
  mir::Builder block = frame.Builder();
  const mir::ExprId value = block.Add(
      mir::Expr{
          .data =
              mir::CastExpr{
                  .operand = BuildEnclosingScopeReceiver(
                      frame, unit, mir::EnclosingHops{})},
          .type = instance});
  const mir::ExprId target = block.Add(
      mir::MakeFieldAccessExpr(
          BuildObjectDeref(unit, block, block.Add(MakeSelfRefExpr(frame))),
          mir::ClassFieldTarget{
              .owner = frame.current_class.id, .slot = member},
          instance));
  block.AppendStmt(
      mir::ExprStmt{
          .expr =
              block.Add(mir::MakeAssignExpr(unit.builtins, target, value))});
}

}  // namespace

auto BindImplicitParameters(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const ClassShape& owner, CallableForm form) -> BoundImplicitParameters {
  struct Takes {
    bool object;
    bool recorded;
  };
  const Takes takes = [&] {
    switch (form) {
      case CallableForm::kInstanceMember:
        return Takes{.object = true, .recorded = false};
      case CallableForm::kTypeAssociated:
        return Takes{.object = false, .recorded = true};
      case CallableForm::kRecordsDeclaringInstance:
        return Takes{.object = true, .recorded = true};
    }
    throw InternalError("BindImplicitParameters: unknown CallableForm");
  }();
  CallableBindings& bindings = *frame.bindings;
  BoundImplicitParameters bound{
      .params = {}, .runs_on = std::nullopt, .frame = frame};
  if (takes.object) {
    const mir::LocalId receiver =
        bindings.Declare(ReceiverOrigin{}, owner.self_pointer_type);
    bound.params.push_back(receiver);
    bound.runs_on = receiver;
    const support::ObjectLifetime lifetime = mir::LifetimeOfLineage(
        mir::ClassRef{frame.current_class.id},
        [&](mir::ClassId cls) { return unit_lowerer.BaseOf(cls); });
    switch (lifetime) {
      case support::ObjectLifetime::kStatic:
        break;
      case support::ObjectLifetime::kManaged:
        HoldReceiverShare(
            unit_lowerer.Unit(), frame, receiver, owner.self_pointer_type);
        break;
    }
  }
  if (takes.recorded && owner.declaring_instance.has_value()) {
    const DeclaringInstance& instance = *owner.declaring_instance;
    const mir::LocalId handed =
        bindings.Declare(DeclaringInstanceOrigin{}, instance.type);
    bound.params.push_back(handed);
    bound.frame = bound.frame.WithStructuralBase(ScopeThroughParameter{});
    if (takes.object) {
      RecordDeclaringInstance(
          unit_lowerer.Unit(), bound.frame, instance.type, instance.member);
    } else {
      bound.runs_on = handed;
    }
  }
  // A body of a class of instances that no object records the run-time class
  // for is handed it -- every such body of an interface class, which has no
  // object -- and the instance the body counts from is reached through it.
  if (takes.recorded && owner.of_instances) {
    const mir::LocalId handed = bindings.Declare(
        RunTimeClassOrigin{},
        mir::RunTimeClassPointer(unit_lowerer.Unit().types));
    bound.params.push_back(handed);
    bound.frame =
        bound.frame.WithOwnRunTimeClass(RunTimeClassThroughParameter{});
    if (!takes.object) bound.runs_on = handed;
  }
  return bound;
}

auto RestoreImplicitParameters(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const ClassShape& owner, CallableForm form, mir::ExprId on)
    -> BoundImplicitParameters {
  CallableBindings& bindings = *frame.bindings;
  mir::Builder block = frame.Builder();
  BoundImplicitParameters bound{
      .params = {}, .runs_on = std::nullopt, .frame = frame};
  const auto restore = [&](mir::LocalId local, mir::TypeId type) {
    block.AppendStmt(
        mir::LocalDeclStmt{
            .target = local,
            .init = block.Add(
                mir::Expr{
                    .data = mir::CastExpr{.operand = on}, .type = type})});
    bound.runs_on = local;
  };
  switch (form) {
    case CallableForm::kInstanceMember:
      restore(
          bindings.DeclareRestoredObject(owner.self_pointer_type),
          owner.self_pointer_type);
      return bound;
    case CallableForm::kTypeAssociated:
      break;
    case CallableForm::kRecordsDeclaringInstance:
      throw InternalError(
          "RestoreImplicitParameters: what records a covergroup's instance in "
          "a new object is a construction, whose text nothing reads without "
          "entering it -- please report this as a bug");
  }
  if (owner.declaring_instance.has_value() && owner.of_instances) {
    throw InternalError(
        "RestoreImplicitParameters: a body run on no object is handed both "
        "the instance its covergroup belongs to and its run-time class -- "
        "please report this as a bug");
  }
  if (owner.declaring_instance.has_value()) {
    const mir::TypeId type = owner.declaring_instance->type;
    restore(bindings.Declare(DeclaringInstanceOrigin{}, type), type);
    bound.frame = bound.frame.WithStructuralBase(ScopeThroughParameter{});
  }
  if (owner.of_instances) {
    const mir::TypeId type =
        mir::RunTimeClassPointer(unit_lowerer.Unit().types);
    restore(bindings.Declare(RunTimeClassOrigin{}, type), type);
    bound.frame =
        bound.frame.WithOwnRunTimeClass(RunTimeClassThroughParameter{});
  }
  return bound;
}

auto BuildOwnRunTimeClass(
    const WalkFrame& frame, const mir::CompilationUnit& unit) -> mir::ExprId {
  if (!frame.own_run_time_class.has_value()) {
    throw InternalError(
        "BuildOwnRunTimeClass: a body of a class that is a type of no "
        "instance has no run-time class to read -- please report this as a "
        "bug");
  }
  mir::Builder block = frame.Builder();
  return std::visit(
      Overloaded{
          [&](const RunTimeClassThroughMember& held) {
            return BuildPrimarySuperOfObject(
                unit, block, block.Add(MakeSelfRefExpr(frame)), held.member,
                held.super_depth);
          },
          [&](const RunTimeClassThroughParameter&) {
            const BodyBindingRef handed =
                frame.bindings->EnsureCarrier(RunTimeClassOrigin{});
            return block.Read(
                block.Add(frame.bindings->MakeBindingPlace(handed, block)));
          }},
      *frame.own_run_time_class);
}

auto BuildRunTimeClassMember(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId object,
    const mir::ClassFieldTarget& member) -> mir::ExprId {
  return block.Add(
      mir::MakeFieldAccessExpr(
          BuildObjectDeref(unit, block, object), member,
          mir::RunTimeClassPointer(unit.types)));
}

auto BuildPrimarySuperOfObject(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId object,
    const mir::ClassFieldTarget& member, std::uint32_t super_depth)
    -> mir::ExprId {
  return block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kRunTimeClassPrimarySuper,
          std::nullopt,
          {block.Read(BuildRunTimeClassMember(unit, block, object, member)),
           mir::BuildMachineCount(unit, block, super_depth)},
          mir::RunTimeClassPointer(unit.types)));
}

auto BuildLoadRunTimeClass(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ClassId cls,
    std::vector<mir::ExprId> instances) -> mir::ExprId {
  return block.Add(
      mir::MakeRuntimeCall(
          unit, block,
          mir::Direct{.target = support::BuiltinFn::kLoadRunTimeClass},
          {BuildDefinitionRead(unit, block, cls),
           mir::BuildMachineArray(
               unit, block, unit.builtins.scope_ptr, std::move(instances))},
          mir::RunTimeClassPointer(unit.types)));
}

auto BuildReachedRunTimeClass(
    const ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::RunTimeClassReach& reach) -> mir::ExprId {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  return std::visit(
      Overloaded{
          [&](const hir::ScopeRunTimeClass& made) {
            return lowerer.EnclosingScopeLowerer().ScopeRunTimeClass(
                frame, made.slot);
          },
          [&](const hir::ClassRunTimeClass& named) {
            return BuildRunTimeClassResolvedClass(
                unit, frame.Builder(), BuildOwnRunTimeClass(frame, unit),
                named.reference);
          }},
      reach);
}

auto BuildImplicitInstanceArgument(
    const ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::InstanceReach& reach) -> mir::ExprId {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const mir::ExprId reached = std::visit(
      Overloaded{
          [&](hir::StructuralHops hops) {
            return BuildEnclosingScopeReceiver(
                frame, unit, mir::EnclosingHops{hops.value});
          },
          [&](const hir::RoutedObjectRef& routed) {
            return lowerer.EnclosingScopeLowerer().RouteEnd(frame, routed.id);
          }},
      reach);
  return frame.Builder().Add(
      mir::Expr{
          .data =
              mir::CastExpr{
                  .operand = frame.Builder().AsValue(unit.types, reached)},
          .type = unit.builtins.scope_ptr});
}

auto BuildRunTimeClassInstance(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId run_time_class, hir::InstancePosition position) -> mir::ExprId {
  return block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kRunTimeClassInstance,
          std::nullopt,
          {run_time_class, mir::BuildMachineCount(unit, block, position.value)},
          unit.builtins.scope_ptr));
}

auto BuildRunTimeClassResolvedClass(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId run_time_class, hir::RunTimeClassReferenceId reference)
    -> mir::ExprId {
  return block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kRunTimeClassResolvedClass,
          std::nullopt,
          {run_time_class,
           mir::BuildMachineCount(unit, block, reference.value)},
          mir::RunTimeClassPointer(unit.types)));
}

auto BuildEnclosingScopeReceiver(
    const WalkFrame& frame, const mir::CompilationUnit& unit,
    mir::EnclosingHops hops) -> mir::ExprId {
  mir::Builder block = frame.Builder();
  // Where the structural scope this body counts from sits: the body itself is
  // that scope, or it reaches the instance its class belongs to through what it
  // holds or was handed.
  mir::ExprId nav = std::visit(
      Overloaded{
          [](const NoScope&) -> mir::ExprId {
            throw InternalError(
                "BuildEnclosingScopeReceiver: a body of a namespace unit "
                "belongs to no instance, so nothing it names is reached "
                "through one");
          },
          [&](const ScopeIsSelf&) {
            return block.Read(block.Add(MakeSelfRefExpr(frame)));
          },
          // The scope declaring the class is the first instance its run-time
          // class is applied to, viewed as the scope's own class as below.
          [&](const ScopeThroughRunTimeClass&) {
            return block.Add(
                mir::Expr{
                    .data =
                        mir::CastExpr{
                            .operand = BuildRunTimeClassInstance(
                                unit, block, BuildOwnRunTimeClass(frame, unit),
                                hir::kDeclaringInstancePosition)},
                    .type = frame.EnclosingClassAtHops(mir::EnclosingHops{0})
                                .cls->self_pointer_type});
          },
          // The instance is held as the base every scope extends, and the
          // body viewing it is one of that scope's unit, which views it as the
          // scope's own class.
          [&](const ScopeThroughMember& through) {
            const mir::ExprId self = block.Add(MakeSelfRefExpr(frame));
            return block.Add(
                mir::Expr{
                    .data =
                        mir::CastExpr{
                            .operand = block.Read(block.Add(
                                mir::MakeFieldAccessExpr(
                                    BuildObjectDeref(unit, block, self),
                                    mir::ClassFieldTarget{
                                        .owner = frame.current_class.id,
                                        .slot = through.member},
                                    unit.builtins.scope_ptr)))},
                    .type = frame.EnclosingClassAtHops(mir::EnclosingHops{0})
                                .cls->self_pointer_type});
          },
          [&](const ScopeThroughParameter&) {
            const BodyBindingRef instance =
                frame.bindings->EnsureCarrier(DeclaringInstanceOrigin{});
            return block.Add(
                mir::Expr{
                    .data =
                        mir::CastExpr{
                            .operand = block.Read(
                                block.Add(frame.bindings->MakeBindingPlace(
                                    instance, block)))},
                    .type = frame.EnclosingClassAtHops(mir::EnclosingHops{0})
                                .cls->self_pointer_type});
          }},
      frame.structural_base);
  // Each step reads the link the class the scope it stands on published keeps,
  // and views what it reached as the class that scope published.
  for (std::uint32_t step = 0; step < hops.value; ++step) {
    const EnclosingClass at =
        frame.EnclosingClassAtHops(mir::EnclosingHops{step});
    const EnclosingClass above =
        frame.EnclosingClassAtHops(mir::EnclosingHops{step + 1});
    if (!at.enclosing.has_value() || !at.published.has_value() ||
        !above.published.has_value()) {
      throw InternalError(
          "BuildEnclosingScopeReceiver: a reference climbs out of a scope no "
          "scope of its unit encloses -- please report this as a bug");
    }
    const mir::ExprId link = block.Read(block.Add(
        mir::MakeFieldAccessExpr(
            BuildObjectDeref(unit, block, ObjectAs(block, nav, *at.published)),
            *at.enclosing, unit.builtins.scope_ptr)));
    nav = ObjectAs(block, link, *above.published);
  }
  return nav;
}

void AppendDeclaringInstanceRecord(
    const UnitLowerer& unit_lowerer, mir::Builder block, mir::ClassId cls,
    mir::ExprId reaches, mir::ExprId instance) {
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target =
                          mir::CallableTarget{
                              .callable =
                                  unit_lowerer.DeclaringInstanceRecorderOf(
                                      cls)},
                      .receiver = BuildObjectDeref(
                          unit_lowerer.Unit(), block, reaches)},
                  {instance}, unit_lowerer.Unit().builtins.void_type))});
}

auto BuildNewObject(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ClassId cls,
    mir::TypeId handle, std::optional<mir::ExprId> instance,
    std::vector<mir::ExprId> arguments) -> mir::ExprId {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  if (!instance.has_value()) {
    return block.ReadLocal(
        DeclareLocal(
            frame, block.Add(
                       mir::MakeNewExpr(
                           block.Add(
                               mir::MakeObjectConstructionExpr(
                                   *mir::AllocatedType(unit.types, handle),
                                   std::move(arguments))),
                           handle))),
        handle);
  }
  const mir::LocalId made =
      DeclareLocal(frame, block.Add(mir::MakeCreatedObjectExpr(handle)));
  AppendDeclaringInstanceRecord(
      unit_lowerer, block, cls, block.ReadLocal(made, handle), *instance);
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target =
                          mir::CallableTarget{
                              .callable = unit_lowerer.ClassConstructor(cls)},
                      .receiver = BuildObjectDeref(
                          unit, block, block.ReadLocal(made, handle))},
                  std::move(arguments), unit.builtins.void_type))});
  return block.ReadLocal(made, handle);
}

auto BuildStructuralFieldAccessExpr(
    const WalkFrame& frame, const mir::CompilationUnit& unit,
    mir::EnclosingHops hops, mir::FieldId var) -> mir::Expr {
  const EnclosingClass owner = frame.EnclosingClassAtHops(hops);
  return BuildStructuralFieldAccessExpr(
      frame, unit, hops, mir::ClassFieldTarget{.owner = owner.id, .slot = var},
      owner.cls->fields.Get(var).type);
}

auto BuildStructuralFieldAccessExpr(
    const WalkFrame& frame, const mir::CompilationUnit& unit,
    mir::EnclosingHops hops, const mir::ClassFieldTarget& field,
    mir::TypeId field_type) -> mir::Expr {
  const mir::ExprId receiver = BuildObjectDeref(
      unit, frame.Builder(), BuildEnclosingScopeReceiver(frame, unit, hops));
  return mir::MakeFieldAccessExpr(receiver, field, field_type);
}

auto BuildReferenceArg(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId cell,
    mir::TypeId pointee) -> mir::ExprId {
  const auto& pointee_ty = unit.types.Get(pointee);
  // Referencing a value that is itself a reference seals to the same final
  // cell: a `VariableRef<T>` taken over a `VariableRef<T>` aliases what that
  // reference aliases, never nesting into `VariableRef<VariableRef<T>>`
  // (LRM 23.3.3.2). The argument is the existing reference itself, as a C++
  // reference initialized from a reference binds what that one binds.
  // A reference held as a member is lent the same way, itself, so a `ref`
  // port bound from it is bound to it rather than to what it names now.
  if (pointee_ty.Borrows()) {
    return block.AsValue(unit.types, cell);
  }
  // The reference aliases the value a variable's cell holds, or the value a
  // net shows, not the cell or the net itself, so the pointee is the value
  // type, not the holder's.
  if (pointee_ty.LentAsItsValue()) {
    pointee = pointee_ty.ValueType();
  }
  const mir::TypeId ref_type = mir::VariableReferenceTo(
      unit.types, support::LibraryDecl::kVariableReference, pointee,
      support::Mutability::kMutable);
  return block.Add(mir::MakeCallExpr(mir::Construct{}, {cell}, ref_type));
}

auto IsThisHandle(const hir::Expr& expr) -> bool {
  const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data);
  return primary != nullptr &&
         std::holds_alternative<hir::ThisHandle>(primary->data);
}

auto BuildThisHandle(const WalkFrame& frame) -> mir::Expr {
  const BodyBindingRef share =
      frame.bindings->EnsureCarrier(ReceiverShareOrigin{});
  return mir::MakeCopyExpr(
      frame.Builder().Add(
          frame.bindings->MakeBindingPlace(share, frame.Builder())),
      frame.bindings->TypeOf(share));
}

}  // namespace lyra::lowering::hir_to_mir

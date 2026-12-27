#include <algorithm>
#include <concepts>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/reads_storage_only.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/clocking_block.hpp"
#include "lyra/lowering/hir_to_mir/constant_value.hpp"
#include "lyra/lowering/hir_to_mir/constraint/randomization.hpp"
#include "lyra/lowering/hir_to_mir/covergroup_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/aggregates.hpp"
#include "lyra/lowering/hir_to_mir/expression/assignment.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/expression/dynamic_cast.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/inside.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/expression/tagged_union.hpp"
#include "lyra/lowering/hir_to_mir/expression/view_names.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/sampled_history.hpp"
#include "lyra/lowering/hir_to_mir/sampled_places.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/subroutine_call.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// `new` allocates an object and initializes it by its constructor, to which the
// actuals flow; the handle owns it from there. A class that is a type of
// instances (LRM 6.22, 8.25) is made of a run-time class, which the object
// records as it is created, before anything runs on it, and in which the code
// of each class of its lineage finds its own. A default the call leaves to
// the class is evaluated on the object, ahead of any of its constructors.
// Either runs on the object between its creation and its constructor, so such
// a construction creates the object apart from entering its constructor.
template <ExprLowerer Lowerer>
auto LowerClassNew(
    Lowerer& lowerer, const WalkFrame& frame, const hir::ClassNewExpr& n,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::TypeId object_type = *mir::AllocatedType(unit.types, result_type);
  if (!n.run_time_class.has_value() &&
      !OmitsAny(lowerer.HirExprs(), n.arguments)) {
    auto actuals = EmitConstructionActuals(
        lowerer, frame, n.class_id, n.arguments, []() -> mir::ExprId {
          throw InternalError(
              "LowerClassNew: a construction omitting nothing evaluates "
              "nothing on its object");
        });
    if (!actuals) return std::unexpected(std::move(actuals.error()));
    std::vector<mir::ExprId> args = *std::move(actuals);
    args.push_back(BuildReportHandedOn(unit, frame));
    return mir::MakeNewExpr(
        frame.Builder().Add(
            mir::MakeObjectConstructionExpr(object_type, std::move(args))),
        result_type);
  }

  BlockBuilder steps(frame);
  const WalkFrame& inner = steps.Frame();
  mir::Builder body = steps.Body();
  std::optional<mir::LocalId> created;
  const auto object = [&]() -> mir::ExprId {
    if (!created.has_value()) {
      created = DeclareLocal(
          inner, body.Add(mir::MakeCreatedObjectExpr(result_type)));
      if (n.run_time_class.has_value()) {
        // Recorded as the object is made, before its constructor runs, since
        // every body run on the object reads it, the constructor's own and
        // those of the classes it extends among them (LRM 8.17).
        body.AppendStmt(
            mir::ExprStmt{
                .expr = body.Add(
                    mir::MakeAssignExpr(
                        unit.builtins,
                        BuildRunTimeClassMember(
                            unit, body, body.ReadLocal(*created, result_type),
                            unit_lowerer.RunTimeClassMemberOf(n.class_id)
                                .member),
                        BuildReachedRunTimeClass(
                            lowerer, inner, *n.run_time_class)))});
      }
    }
    return BuildObjectPointer(
        unit, body, body.ReadLocal(*created, result_type));
  };
  auto actuals =
      EmitConstructionActuals(lowerer, inner, n.class_id, n.arguments, object);
  if (!actuals) return std::unexpected(std::move(actuals.error()));
  std::vector<mir::ExprId> args = *std::move(actuals);
  args.push_back(BuildReportHandedOn(unit, inner));
  body.AppendStmt(
      mir::ExprStmt{
          .expr = body.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target =
                          mir::CallableTarget{
                              .callable = unit_lowerer.ClassConstructor(
                                  unit_lowerer.ClassIdentity(n.class_id))},
                      .receiver = BuildObjectDeref(unit, body, object())},
                  std::move(args), unit.builtins.void_type))});
  return steps.Build(body.ReadLocal(*created, result_type));
}

// A shallow copy (LRM 8.12) is of the class the source's object is, which only
// the object knows, so it is the library's, entered on the object through its
// class's definition. The handle is opened as an access's receiver is, so a
// copy of null fails the design (LRM 8.4).
template <ExprLowerer Lowerer>
auto LowerCopyClass(
    Lowerer& lowerer, const WalkFrame& frame, const hir::CopyClassExpr& copy,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  auto source = lowerer.LowerExpr(lowerer.HirExprs().Get(copy.source), frame);
  if (!source) return std::unexpected(std::move(source.error()));
  return BuildBuiltinMethodCall(
      unit, block, support::BuiltinFn::kCloneObject, std::nullopt,
      {block.AsValue(unit.types, block.Add(*std::move(source)))}, result_type);
}

// The base a member its type fixes is named through, as an expression evaluated
// for its effect and its value let go (LRM 11.3.5), as clang emits a static
// member's base ignored before the member. Nothing where the base only reads
// storage, which leaves nothing to observe, as clang loads no lvalue it
// ignores.
template <ExprLowerer Lowerer>
auto LowerIgnoredBase(
    Lowerer& lowerer, const WalkFrame& frame,
    const hir::StaticMemberAccessExpr& e)
    -> diag::Result<std::optional<mir::Expr>> {
  if (hir::ReadsStorageOnly(
          lowerer.Owner().Hir(), lowerer.HirExprs(), e.base_value)) {
    return std::nullopt;
  }
  auto base =
      lowerer.LowerIgnoredExpr(lowerer.HirExprs().Get(e.base_value), frame);
  if (!base) return std::unexpected(std::move(base.error()));
  return *std::move(base);
}

// What a member the base's type fixes gives, named through a value of that
// type: the base evaluated, then the member's value.
template <ExprLowerer Lowerer>
auto LowerHirStaticMemberAccessExpr(
    Lowerer& lowerer, const WalkFrame& frame,
    const hir::StaticMemberAccessExpr& e) -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  auto base = LowerIgnoredBase(lowerer, steps.Frame(), e);
  if (!base) return std::unexpected(std::move(base.error()));
  if (base->has_value()) {
    mir::Builder body = steps.Body();
    body.AppendStmt(mir::ExprStmt{.expr = body.Add(**std::move(base))});
  }
  auto member =
      lowerer.LowerExpr(lowerer.HirExprs().Get(e.member), steps.Frame());
  if (!member) return member;
  return steps.Build(steps.Body().Add(*std::move(member)));
}

// The storage such a member is, named as a part: the base evaluated, then the
// member's place, so a write through the expression lands in the class's
// storage.
template <ExprLowerer Lowerer>
auto LowerHirStaticMemberAccessExprPath(
    Lowerer& lowerer, const WalkFrame& frame,
    const hir::StaticMemberAccessExpr& e) -> diag::Result<AccessPath> {
  BlockBuilder steps(frame);
  auto base = LowerIgnoredBase(lowerer, steps.Frame(), e);
  if (!base) return std::unexpected(std::move(base.error()));
  if (base->has_value()) {
    mir::Builder body = steps.Body();
    body.AppendStmt(mir::ExprStmt{.expr = body.Add(**std::move(base))});
  }
  auto member =
      lowerer.LowerAccessPath(lowerer.HirExprs().Get(e.member), steps.Frame());
  if (!member) return std::unexpected(std::move(member.error()));
  // A static member is a name, which descends into no part and is storage of
  // the class, never a property of an object.
  if (!member->descent.empty()) {
    throw InternalError(
        "LowerHirStaticMemberAccessExprPath: a static member names a part of "
        "it -- please report this as a bug");
  }
  return AccessPath{
      .owner = frame.Builder().Add(
          steps.BuildPlace(lowerer.Owner().Unit().types, OwnerPlace(*member))),
      .descent = {}};
}

// Whether `expr` names a constant a scope holds (LRM 6.20), by a route or
// through a virtual interface.
template <ExprLowerer L>
auto NamesConstant(const L& lowerer, const hir::Expr& expr) -> bool {
  if (const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data)) {
    const auto* routed = std::get_if<hir::RoutedValueRef>(&primary->data);
    return routed != nullptr &&
           std::holds_alternative<hir::ConstantStorage>(
               hir::CellOf(lowerer.EnclosingScopeLowerer()
                               .HirScope()
                               .routes.values.Get(routed->id)
                               .leaf)
                   .storage);
  }
  if (const auto* access =
          std::get_if<hir::InterfaceMemberAccessExpr>(&expr.data)) {
    const auto* member =
        std::get_if<hir::PublishedMemberId>(&access->component);
    return member != nullptr &&
           std::holds_alternative<hir::ConstantStorage>(
               lowerer.Owner()
                   .Hir()
                   .scope_classes.Signature(access->scope_class)
                   .members.Get(*member)
                   .storage);
  }
  return false;
}

// Whether `expr`, read as of the Preponed region, answers with a value its
// storage kept. A variable a body declares is automatic -- a `ref` formal among
// them -- and keeps none, its sampled value being its current one (LRM
// 16.5.1). A constant has one value throughout (LRM 6.20).
template <ExprLowerer L>
auto KeepsSampledValue(const L& lowerer, const hir::Expr& expr) -> bool {
  return !ProceduralVarRead(expr).has_value() && !NamesConstant(lowerer, expr);
}

// A read of storage whose sampled value Lyra does not yet keep.
auto SampledReadNotKept(source::SpanId span) -> diag::Result<void> {
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedExpressionForm,
      "a sampled value of storage reached this way is not yet supported");
}

// States, to the scope whose bodies are lowered, the storage `primary` names,
// read as its sampled value: that scope arms it, so the read answers with what
// the storage held in the Preponed region (LRM 16.5.1). A property lies in an
// object, whose class its access states it to; nothing else a primary names
// here is storage the scope arms.
auto RequireSampledPrimary(
    const WalkFrame& frame, const hir::Primary& primary, source::SpanId span)
    -> diag::Result<void> {
  const auto require = [&](hir::ValueTarget cell) -> diag::Result<void> {
    frame.SampledPlacesOfScope().Require(std::move(cell));
    return {};
  };
  const auto scope_arms_nothing = []() -> diag::Result<void> { return {}; };
  return std::visit(
      Overloaded{
          [&](const hir::RoutedValueRef& r) { return require(r); },
          [&](const hir::NamespaceValueRef& r) { return require(r); },
          [&](const hir::StaticPropertyRef& r) { return require(r); },
          [&](const hir::ProceduralVarRef&) { return scope_arms_nothing(); },
          [&](const hir::RoutedViewPlaceRef&) {
            return SampledReadNotKept(span);
          },
          [&](const hir::RoutedViewValueRef&) {
            return SampledReadNotKept(span);
          },
          [&](const hir::RoutedObjectRef&) { return SampledReadNotKept(span); },
          [&](const hir::ClassPropertyRef&) { return scope_arms_nothing(); },
          [&](const hir::ScopeArgumentRef&) {
            return SampledReadNotKept(span);
          },
          [&](const hir::IntegerLiteral&) { return scope_arms_nothing(); },
          [&](const hir::StringLiteral&) { return scope_arms_nothing(); },
          [&](const hir::RealLiteral&) { return scope_arms_nothing(); },
          [&](const hir::NullLiteral&) { return scope_arms_nothing(); },
          [&](const hir::ThisHandle&) { return scope_arms_nothing(); },
          [&](const hir::RandomizedObject&) { return scope_arms_nothing(); },
          [&](const hir::QueueLastIndex&) { return scope_arms_nothing(); },
          [&](const hir::IterationBindingRef&) { return scope_arms_nothing(); },
          [&](const hir::PatternVarRef&) { return scope_arms_nothing(); }},
      primary);
}

// States, to the scope whose bodies are lowered, the storage `expr` names where
// it is read as its sampled value, which `expr` reaches as a whole cell: a
// name, a static property named through a class or an object, or a member
// reached through a virtual interface, which lies in whichever instance of
// the interface the handle names, so every one arms it.
template <ExprLowerer L>
auto RequireSampledRead(
    const L& lowerer, const WalkFrame& frame, const hir::Expr& expr)
    -> diag::Result<void> {
  if (const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data)) {
    return RequireSampledPrimary(frame, primary->data, expr.span);
  }
  if (const auto* access =
          std::get_if<hir::StaticMemberAccessExpr>(&expr.data)) {
    return RequireSampledRead(
        lowerer, frame, lowerer.HirExprs().Get(access->member));
  }
  if (const auto* access =
          std::get_if<hir::InterfaceMemberAccessExpr>(&expr.data)) {
    if (const auto* member =
            std::get_if<hir::PublishedMemberId>(&access->component)) {
      frame.SampledPlacesOfScope().Require(
          MemberOfEveryScope{
              .scope_class = access->scope_class, .member = *member});
      return {};
    }
  }
  return SampledReadNotKept(expr.span);
}

// Whether the source wrote the conversion as a cast to a type, whose value is
// what a variable of that type would hold after being assigned the operand (LRM
// 6.24.1). Any other conversion stands where something else takes its value.
auto IsStaticCast(hir::ConversionKind kind) -> bool {
  switch (kind) {
    case hir::ConversionKind::kExplicit:
    case hir::ConversionKind::kBitstreamCast:
      return true;
    case hir::ConversionKind::kImplicit:
    case hir::ConversionKind::kPropagated:
    case hir::ConversionKind::kStreamingConcat:
    case hir::ConversionKind::kConstCast:
    case hir::ConversionKind::kCondition:
      return false;
  }
  throw InternalError("expression lowering: unknown hir::ConversionKind");
}

// A call of randomization reached from a structural expression.
auto OutsideAProcedure(source::SpanId span) -> diag::Result<mir::Expr> {
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedExpressionForm,
      "randomization outside a procedure is not yet supported");
}

// The one expression dispatcher, shared by both pass classes. An expression's
// meaning does not depend on whether a process body or a structural scope
// encloses it, so every context-free kind routes to one shared handler listed
// exactly once -- a kind cannot be wired in one context and forgotten in the
// other. The one real difference is parameterized inline: a bare name resolves
// to different storage per scope. What an observable cell holds is named by
// reading the cell, so the result is value-typed. An expression naming storage
// comes out as that place, unread, as rustc's `as_place` leaves it: an access
// to a part of it reaches the part where it lies.
template <ExprLowerer L>
auto LowerAsPlaceAt(L& lowerer, const hir::Expr& expr, WalkFrame frame)
    -> diag::Result<mir::Expr> {
  constexpr bool kProcedural = std::same_as<L, ProcessLowerer>;
  const mir::TypeId result_type = lowerer.Owner().TranslateType(expr.type);
  auto raw_or = std::visit(
      Overloaded{
          [&](const hir::PrimaryExpr& p) -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerHirPrimaryExprProc(
                  lowerer, frame, p.data, result_type);
            } else {
              return LowerHirPrimaryExprStructural(
                  lowerer, frame, p.data, result_type);
            }
          },
          [&](const hir::UnaryExpr& u) -> diag::Result<mir::Expr> {
            return LowerHirUnaryExpr(lowerer, frame, u, result_type);
          },
          [&](const hir::BinaryExpr& b) -> diag::Result<mir::Expr> {
            return LowerHirBinaryExpr(lowerer, frame, b, result_type);
          },
          [&](const hir::ConditionalExpr& c) -> diag::Result<mir::Expr> {
            return LowerHirConditionalExpr(lowerer, frame, c, result_type);
          },
          [&](const hir::AssignExpr& a) -> diag::Result<mir::Expr> {
            return LowerHirAssignExpr(lowerer, frame, a, result_type);
          },
          [&](const hir::IncDecExpr& inc) -> diag::Result<mir::Expr> {
            return LowerHirIncDecExpr(lowerer, frame, inc, result_type);
          },
          [&](const hir::ConversionExpr& cv) -> diag::Result<mir::Expr> {
            auto converted =
                LowerHirConversionExpr(lowerer, frame, cv, result_type);
            if (!converted || !IsStaticCast(cv.kind)) {
              return converted;
            }
            mir::Builder block = frame.Builder();
            return block.Get(BuildDeclaredValue(
                lowerer.Owner(), block, expr.type,
                block.Add(*std::move(converted))));
          },
          [&](const hir::ConstantExpr& c) -> diag::Result<mir::Expr> {
            return LowerHirConstantValue(
                lowerer.Owner().Unit(), frame.Builder(), c.value, result_type);
          },
          [&](const hir::ElaborationConstantExpr& c)
              -> diag::Result<mir::Expr> {
            return lowerer.EnclosingScopeLowerer().ElaborationConstant(
                frame, c.constant);
          },
          [&](const hir::CallExpr& c) -> diag::Result<mir::Expr> {
            return LowerHirCallExpr(lowerer, frame, c, expr.span, result_type);
          },
          // An omitted argument's default is the callee's to evaluate, on the
          // callee's receiver, so the call holding it lowers it.
          [&](const hir::CalleeDefaultExpr&) -> diag::Result<mir::Expr> {
            throw InternalError(
                "expression lowering: an omitted argument's default is lowered "
                "by the call it stands in, never on its own");
          },
          // LRM 11.4.13: a value range has no value of its own -- it only
          // means something as an operand of a membership test, and the
          // lowering of that test consumes it directly. Reaching the generic
          // dispatcher means it appeared where slang would not have put one.
          [&](const hir::ValueRangeExpr&) -> diag::Result<mir::Expr> {
            throw InternalError(
                "expression lowering: a value range is lowered by the "
                "membership test that consumes it, never on its own");
          },
          [&](const hir::InsideExpr& in) -> diag::Result<mir::Expr> {
            return LowerHirInsideExpr(lowerer, frame, in, result_type);
          },
          [&](const hir::ElementSelectExpr& sel) -> diag::Result<mir::Expr> {
            return LowerHirElementSelectExpr(lowerer, frame, sel, result_type);
          },
          [&](const hir::RangeSelectExpr& sel) -> diag::Result<mir::Expr> {
            return LowerHirRangeSelectExpr(lowerer, frame, sel, result_type);
          },
          [&](const hir::MemberAccessExpr& sel) -> diag::Result<mir::Expr> {
            return LowerHirMemberAccessExpr(lowerer, frame, sel, result_type);
          },
          [&](const hir::ClassPropertyAccessExpr& sel)
              -> diag::Result<mir::Expr> {
            return LowerHirClassPropertyAccessExpr(
                lowerer, frame, sel, result_type);
          },
          [&](const hir::StaticMemberAccessExpr& sel)
              -> diag::Result<mir::Expr> {
            return LowerHirStaticMemberAccessExpr(lowerer, frame, sel);
          },
          [&](const hir::InterfaceMemberAccessExpr& sel)
              -> diag::Result<mir::Expr> {
            return LowerHirInterfaceMemberAccessExpr(
                lowerer, frame, sel, result_type);
          },
          [&](const hir::InterfaceInstanceAccessExpr& sel)
              -> diag::Result<mir::Expr> {
            return LowerHirInterfaceInstanceAccessExpr(
                lowerer, frame, sel, result_type);
          },
          [&](const hir::ConcatExpr& c) -> diag::Result<mir::Expr> {
            return LowerHirConcatExpr(lowerer, frame, c, result_type);
          },
          [&](const hir::StreamingConcatExpr& s) -> diag::Result<mir::Expr> {
            return LowerHirStreamingConcatExpr(lowerer, frame, s);
          },
          [&](const hir::ReplicationExpr& r) -> diag::Result<mir::Expr> {
            return LowerHirReplicationExpr(lowerer, frame, r, result_type);
          },
          [&](const hir::AssignmentPatternExpr& a) -> diag::Result<mir::Expr> {
            return LowerHirAssignmentPatternExpr(
                lowerer, frame, a, expr.type, result_type);
          },
          [&](const hir::AssignmentPatternReplicationExpr& a)
              -> diag::Result<mir::Expr> {
            return LowerHirAssignmentPatternReplicationExpr(
                lowerer, frame, a, expr.type, result_type);
          },
          [&](const hir::AssignmentPatternKeyedExpr& k)
              -> diag::Result<mir::Expr> {
            return LowerHirAssignmentPatternKeyedExpr(
                lowerer, frame, k, expr.type, result_type);
          },
          [&](const hir::DynamicArrayNewExpr& n) -> diag::Result<mir::Expr> {
            return LowerHirDynamicArrayNewExpr(
                lowerer, frame, n, expr.type, result_type);
          },
          [&](const hir::AssociativeAssignmentPatternExpr& a)
              -> diag::Result<mir::Expr> {
            return LowerHirAssociativeAssignmentPatternExpr(
                lowerer, frame, a, result_type);
          },
          [&](const hir::ClassNewExpr& n) -> diag::Result<mir::Expr> {
            return LowerClassNew(lowerer, frame, n, result_type);
          },
          [&](const hir::CopyClassExpr& c) -> diag::Result<mir::Expr> {
            return LowerCopyClass(lowerer, frame, c, result_type);
          },
          [&](const hir::TaggedUnionExpr& t) -> diag::Result<mir::Expr> {
            return LowerHirTaggedUnionExpr(
                lowerer, frame, t, expr.type, result_type);
          },
          [&](const hir::DynamicCastExpr& c) -> diag::Result<mir::Expr> {
            return LowerHirDynamicCastExpr(lowerer, frame, c, result_type);
          },
          [&](const hir::CovergroupNewExpr& n) -> diag::Result<mir::Expr> {
            return LowerCovergroupNewExpr(lowerer, frame, n, result_type);
          },
          [&](const hir::CovergroupMethodCallExpr& call)
              -> diag::Result<mir::Expr> {
            return LowerCovergroupMethodCallExpr(lowerer, frame, call);
          },
          [&](const hir::CovergroupOptionsExpr& options)
              -> diag::Result<mir::Expr> {
            auto path = CovergroupOptionsPath(lowerer, frame, options);
            if (!path) return std::unexpected(std::move(path.error()));
            return PathAsPlaceExpr(
                lowerer.Owner().Unit(), frame.Builder(), *path);
          },
          // A call of `randomize()` in a structural expression -- a continuous
          // assignment, a port connection -- is refused where it is read, so
          // only a procedure reaches here with one. A mode call is not, and a
          // structural one is not yet carried out.
          [&](const hir::RandomizeExpr& r) -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerRandomizeExpr(lowerer, frame, r, result_type);
            } else {
              throw InternalError(
                  "HIR->MIR randomize: a structural expression calls "
                  "randomize(), which reading the source refuses");
            }
          },
          [&](const hir::RandModeSetExpr& m) -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerRandModeSetExpr(lowerer, frame, m);
            } else {
              return OutsideAProcedure(expr.span);
            }
          },
          [&](const hir::RandModeGetExpr& m) -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerRandModeGetExpr(lowerer, frame, m, result_type);
            } else {
              return OutsideAProcedure(expr.span);
            }
          },
          [&](const hir::ConstraintModeSetExpr& m) -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerConstraintModeSetExpr(lowerer, frame, m);
            } else {
              return OutsideAProcedure(expr.span);
            }
          },
          [&](const hir::ConstraintModeGetExpr& m) -> diag::Result<mir::Expr> {
            if constexpr (kProcedural) {
              return LowerConstraintModeGetExpr(lowerer, frame, m, result_type);
            } else {
              return OutsideAProcedure(expr.span);
            }
          },
      },
      expr.data);
  if (!raw_or) return raw_or;
  const bool keeps_sampled_value = KeepsSampledValue(lowerer, expr);
  // A read answering with the Preponed value is what makes its storage one the
  // scope samples, so the two are decided here together.
  if (frame.reads_as_of == ReadsAsOf::kPreponed && keeps_sampled_value &&
      lowerer.Owner().Unit().types.Get(raw_or->type).DereferencesToStorage()) {
    if (auto required = RequireSampledRead(lowerer, frame, expr); !required) {
      return std::unexpected(std::move(required.error()));
    }
  }
  return PlaceContents(
      lowerer.Owner().Unit(), frame, *std::move(raw_or), keeps_sampled_value);
}

// The sampled value of a clocking block input `expr` reads, where the walk
// reads sampled values: what the block samples at its event (LRM 16.5.1),
// rather than the input's own cell, which holds the previous event's sample
// until the block's sampling of this event has written it.
template <ExprLowerer L>
auto ReadOfClockingInput(
    L& lowerer, const hir::Expr& expr, const WalkFrame& frame)
    -> std::optional<diag::Result<mir::Expr>> {
  if (frame.reads_as_of != ReadsAsOf::kPreponed) return std::nullopt;
  const StructuralScopeLowerer* scope = nullptr;
  if constexpr (std::same_as<L, ProcessLowerer>) {
    if (!lowerer.HasEnclosingScope()) return std::nullopt;
    scope = &lowerer.EnclosingScopeLowerer();
  } else {
    scope = &lowerer;
  }
  const std::optional<ClockingInputRef> input =
      ClockingInputReadBy(*scope, expr);
  if (!input.has_value()) return std::nullopt;
  return LowerClockingSample(*scope, frame, *input);
}

template <ExprLowerer L>
auto LowerAsPlaceImpl(L& lowerer, const hir::Expr& expr, WalkFrame frame)
    -> diag::Result<mir::Expr> {
  const diag::FailureContext at(expr.span);
  // Read as of an earlier tick, a piece of the operand a history kept is what
  // that history holds of that tick (LRM 16.9.3).
  if (auto kept = ReadOfKeptPiece(lowerer, expr, frame.WithSpan(expr.span))) {
    return mir::LoweredFrom(*std::move(kept), expr.span);
  }
  if (auto sample =
          ReadOfClockingInput(lowerer, expr, frame.WithSpan(expr.span))) {
    return mir::LoweredFrom(*std::move(sample), expr.span);
  }
  return mir::LoweredFrom(
      LowerAsPlaceAt(lowerer, expr, frame.WithSpan(expr.span)), expr.span);
}

// The same expression where a value is wanted: a place standing there is read,
// as Sema wraps an lvalue operand in its lvalue-to-rvalue conversion.
template <ExprLowerer L>
auto LowerExprImpl(L& lowerer, const hir::Expr& expr, WalkFrame frame)
    -> diag::Result<mir::Expr> {
  auto lowered = LowerAsPlaceImpl(lowerer, expr, frame);
  if (!lowered) {
    return lowered;
  }
  return mir::LoweredFrom<mir::Expr>(
      frame.WithSpan(expr.span).Builder().AsValue(
          lowerer.Owner().Unit().types, *std::move(lowered)),
      expr.span);
}

// The dispatcher for an expression named as a part rather than read, shared by
// both pass classes. Addressable kinds only, and no cell is asked for what it
// holds, so an observable-cell leaf flows out as the bare cell. It peels rather
// than composes: a kind that reaches a part of a value adds one step to the
// descent and recurses, and every other kind is the place the descent bottoms
// out in. What it answers with is only a statement of which part is named: the
// part is neither read nor written here, and the one thing appended is the
// binding of a value the path is reached through where the path takes it more
// than once.
template <ExprLowerer L>
auto LowerAccessPathAt(L& lowerer, const hir::Expr& expr, WalkFrame frame)
    -> diag::Result<AccessPath> {
  constexpr bool kProcedural = std::same_as<L, ProcessLowerer>;
  const mir::TypeId result_type = lowerer.Owner().TranslateType(expr.type);
  // A kind that reaches no part of a value is the place that owns one, so what
  // it lowers to is a path that descends nowhere.
  const auto as_place =
      [&](diag::Result<mir::Expr> lowered) -> diag::Result<AccessPath> {
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    return AccessPath{
        .owner = frame.Builder().Add(*std::move(lowered)), .descent = {}};
  };
  const auto names_no_storage = []() -> diag::Result<AccessPath> {
    throw InternalError(
        "access path lowering: an expression that names no storage was named "
        "as a part");
  };
  if (const auto view = ViewNameUseOf(lowerer, expr)) {
    return LowerViewNamePlace(lowerer, frame, *view);
  }
  return std::visit(
      Overloaded{
          [&](const hir::PrimaryExpr& p) -> diag::Result<AccessPath> {
            if constexpr (kProcedural) {
              // A property named bare is one of the object the method runs on
              // (LRM 8.4), and a write to it is opened on that object.
              if (const auto* property =
                      std::get_if<hir::ClassPropertyRef>(&p.data)) {
                return PropertyPath(
                    lowerer, frame, frame.Builder().Add(MakeSelfRefExpr(frame)),
                    ObjectIs::kThis, property->target, result_type);
              }
              return as_place(
                  LowerHirPrimaryExprProc(lowerer, frame, p.data, result_type));
            } else {
              return as_place(LowerHirPrimaryExprStructural(
                  lowerer, frame, p.data, result_type));
            }
          },
          [&](const hir::ElementSelectExpr& sel) -> diag::Result<AccessPath> {
            return LowerHirElementSelectExprPath(
                lowerer, frame, sel, result_type);
          },
          [&](const hir::RangeSelectExpr& sel) -> diag::Result<AccessPath> {
            return LowerHirRangeSelectExprPath(
                lowerer, frame, sel, result_type);
          },
          [&](const hir::MemberAccessExpr& sel) -> diag::Result<AccessPath> {
            return LowerHirMemberAccessExprPath(
                lowerer, frame, sel, result_type);
          },
          [&](const hir::ClassPropertyAccessExpr& sel)
              -> diag::Result<AccessPath> {
            return LowerHirClassPropertyAccessExprPath(
                lowerer, frame, sel, result_type);
          },
          [&](const hir::StaticMemberAccessExpr& sel)
              -> diag::Result<AccessPath> {
            return LowerHirStaticMemberAccessExprPath(lowerer, frame, sel);
          },
          [&](const hir::InterfaceMemberAccessExpr& sel)
              -> diag::Result<AccessPath> {
            return as_place(LowerHirInterfaceMemberAccessExpr(
                lowerer, frame, sel, result_type));
          },
          // The front end verifies that an assignment's target is an lvalue
          // whose every element can be assigned to, and refuses the program
          // otherwise, so a form arriving here that reaches no storage means a
          // target was lowered to something the source did not name. A join of
          // lvalues (LRM A.8.5) stands for several places and is not one: a
          // write takes it as an lvalue, and what asks for one place here -- a
          // `ref` actual -- is something the front end refuses a join for.
          [&](const hir::ConcatExpr&) { return names_no_storage(); },
          [&](const hir::StreamingConcatExpr&) { return names_no_storage(); },
          [&](const hir::UnaryExpr&) { return names_no_storage(); },
          [&](const hir::BinaryExpr&) { return names_no_storage(); },
          [&](const hir::ConditionalExpr&) { return names_no_storage(); },
          [&](const hir::AssignExpr&) { return names_no_storage(); },
          [&](const hir::IncDecExpr&) { return names_no_storage(); },
          [&](const hir::CallExpr&) { return names_no_storage(); },
          [&](const hir::CalleeDefaultExpr&) { return names_no_storage(); },
          [&](const hir::ConversionExpr&) { return names_no_storage(); },
          [&](const hir::ConstantExpr&) { return names_no_storage(); },
          [&](const hir::ElaborationConstantExpr&) {
            return names_no_storage();
          },
          [&](const hir::InterfaceInstanceAccessExpr&) {
            return names_no_storage();
          },
          [&](const hir::ValueRangeExpr&) { return names_no_storage(); },
          [&](const hir::InsideExpr&) { return names_no_storage(); },
          [&](const hir::ReplicationExpr&) { return names_no_storage(); },
          [&](const hir::AssignmentPatternExpr&) { return names_no_storage(); },
          [&](const hir::AssignmentPatternReplicationExpr&) {
            return names_no_storage();
          },
          [&](const hir::AssignmentPatternKeyedExpr&) {
            return names_no_storage();
          },
          [&](const hir::AssociativeAssignmentPatternExpr&) {
            return names_no_storage();
          },
          [&](const hir::DynamicArrayNewExpr&) { return names_no_storage(); },
          [&](const hir::ClassNewExpr&) { return names_no_storage(); },
          [&](const hir::CopyClassExpr&) { return names_no_storage(); },
          [&](const hir::TaggedUnionExpr&) { return names_no_storage(); },
          [&](const hir::DynamicCastExpr&) { return names_no_storage(); },
          [&](const hir::CovergroupNewExpr&) { return names_no_storage(); },
          [&](const hir::CovergroupMethodCallExpr&) {
            return names_no_storage();
          },
          [&](const hir::CovergroupOptionsExpr& options) {
            return CovergroupOptionsPath(lowerer, frame, options);
          },
          [&](const hir::RandomizeExpr&) { return names_no_storage(); },
          [&](const hir::RandModeSetExpr&) { return names_no_storage(); },
          [&](const hir::RandModeGetExpr&) { return names_no_storage(); },
          [&](const hir::ConstraintModeSetExpr&) { return names_no_storage(); },
          [&](const hir::ConstraintModeGetExpr&) { return names_no_storage(); },
      },
      expr.data);
}

template <ExprLowerer L>
auto LowerAccessPathImpl(L& lowerer, const hir::Expr& expr, WalkFrame frame)
    -> diag::Result<AccessPath> {
  const diag::FailureContext at(expr.span);
  if (auto kept = ReadOfKeptPiece(lowerer, expr, frame.WithSpan(expr.span))) {
    if (!*kept) return std::unexpected(std::move(kept->error()));
    return AccessPath{
        .owner = frame.WithSpan(expr.span).Builder().Add(**std::move(kept)),
        .descent = {}};
  }
  return diag::WithFallbackSpan(
      LowerAccessPathAt(lowerer, expr, frame.WithSpan(expr.span)), expr.span);
}

// An expression whose value nothing reads, shared by both pass classes. A write
// is then the write alone, as clang's `EmitIgnoredExpr` emits an assignment
// without its result; only where the source reads one does the lowering hold
// what it stored. Every other expression is its value, discarded.
template <ExprLowerer L>
auto LowerIgnoredExprImpl(L& lowerer, const hir::Expr& expr, WalkFrame frame)
    -> diag::Result<mir::Expr> {
  const diag::FailureContext at(expr.span);
  const WalkFrame written = frame.WithSpan(expr.span);
  if (const auto* assign = std::get_if<hir::AssignExpr>(&expr.data)) {
    return mir::LoweredFrom(
        LowerHirAssignWrite(lowerer, written, *assign), expr.span);
  }
  if (const auto* inc = std::get_if<hir::IncDecExpr>(&expr.data)) {
    return mir::LoweredFrom(
        LowerHirIncDecWrite(lowerer, written, *inc), expr.span);
  }
  return LowerExprImpl(lowerer, expr, frame);
}

// The part `expr` names as the target of a write, shared by both pass classes:
// the path, with whatever the write names more than once evaluated where the
// statement is reached.
template <ExprLowerer L>
auto LowerLhsExprImpl(L& lowerer, const hir::Expr& expr, WalkFrame frame)
    -> diag::Result<AccessPath> {
  auto target = LowerAccessPathImpl(lowerer, expr, frame);
  if (!target) return std::unexpected(std::move(target.error()));
  const WalkFrame written = frame.WithSpan(expr.span);
  // A write to bits of a character reads the character before putting it back,
  // so the target is settled once for both (LRM 11.5.1, 6.16.2).
  if (WritesBitsOfACharacter(*target)) {
    *target = Settled(lowerer.Owner().Unit(), written, *std::move(target));
  }
  return target;
}

// Whether `expr` is an argument of a call `frame` lowers after its statement,
// which that statement evaluates (LRM 16.4). The lowering is handed the node
// rather than its id, so an operand is recognized by the node's address.
auto IsArgumentEvaluatedEarlier(
    const ProcessLowerer& lowerer, const hir::Expr& expr,
    const WalkFrame& frame) -> bool {
  if (frame.arguments_evaluated_earlier == nullptr) {
    return false;
  }
  return std::ranges::any_of(
      frame.arguments_evaluated_earlier->operands, [&](hir::ExprId operand) {
        return &lowerer.HirBody().exprs.Get(operand) == &expr;
      });
}

// `expr` lowered where `statement` stands and held there in a local a body
// made later reaches by capture.
auto EvaluatedAtStatement(
    ProcessLowerer& lowerer, const hir::Expr& expr, const WalkFrame& statement)
    -> diag::Result<BindingOriginId> {
  auto value = lowerer.LowerExpr(expr, statement);
  if (!value) return std::unexpected(std::move(value.error()));
  mir::Builder at = statement.Builder();
  return DeclareSynthesizedLocal(
      lowerer.Owner(), statement,
      at.AsValue(lowerer.Owner().Unit().types, at.Add(*std::move(value))));
}

// Where the argument `expr` lies as the statement evaluated it, in the body
// the call is made in.
auto ArgumentEvaluatedEarlier(
    ProcessLowerer& lowerer, const hir::Expr& expr, const WalkFrame& frame)
    -> diag::Result<mir::Expr> {
  auto origin = EvaluatedAtStatement(
      lowerer, expr, *frame.arguments_evaluated_earlier->statement);
  if (!origin) return std::unexpected(std::move(origin.error()));
  return frame.bindings->MakeBindingPlace(
      frame.bindings->EnsureCarrier(*origin), frame.Builder());
}

// Where the value `expr` is bound to lies in the body `frame` lowers, if the
// frame binds it: every use of the expression names it, a reference formal
// binding it included (LRM 13.5.2).
auto BoundPlace(
    const ProcessLowerer& lowerer, const hir::Expr& expr,
    const WalkFrame& frame) -> std::optional<mir::Expr> {
  for (const BoundExpr& bound : frame.bound_exprs) {
    if (&lowerer.HirBody().exprs.Get(bound.expr) == &expr) {
      return frame.bindings->MakeBindingPlace(
          frame.bindings->EnsureCarrier(bound.origin), frame.Builder());
    }
  }
  return std::nullopt;
}

// Where the value of `expr` lies, if the frame binds it: what it is bound to
// holds the value itself, or refers to the storage holding it.
auto BoundContents(
    const ProcessLowerer& lowerer, const hir::Expr& expr,
    const WalkFrame& frame) -> std::optional<mir::Expr> {
  return BoundPlace(lowerer, expr, frame).transform([&](mir::Expr bound) {
    return PlaceContents(
        lowerer.Owner().Unit(), frame, std::move(bound), false);
  });
}

}  // namespace

auto ProcessLowerer::SaveValues(
    std::span<const hir::ExprId> saved, const WalkFrame& statement)
    -> diag::Result<std::vector<BoundExpr>> {
  std::vector<BoundExpr> values;
  values.reserve(saved.size());
  for (const hir::ExprId expr : saved) {
    auto origin =
        EvaluatedAtStatement(*this, HirBody().exprs.Get(expr), statement);
    if (!origin) return std::unexpected(std::move(origin.error()));
    values.push_back(BoundExpr{.expr = expr, .origin = *origin});
  }
  return values;
}

auto ProcessLowerer::LowerExpr(const hir::Expr& expr, WalkFrame frame)
    -> diag::Result<mir::Expr> {
  if (std::optional<mir::Expr> bound = BoundContents(*this, expr, frame)) {
    return frame.Builder().AsValue(Owner().Unit().types, *std::move(bound));
  }
  if (IsArgumentEvaluatedEarlier(*this, expr, frame)) {
    auto place = ArgumentEvaluatedEarlier(*this, expr, frame);
    if (!place) return std::unexpected(std::move(place.error()));
    return frame.Builder().AsValue(Owner().Unit().types, *std::move(place));
  }
  return LowerExprImpl(*this, expr, frame);
}

auto ProcessLowerer::LowerAsPlace(const hir::Expr& expr, WalkFrame frame)
    -> diag::Result<mir::Expr> {
  if (std::optional<mir::Expr> bound = BoundContents(*this, expr, frame)) {
    return *std::move(bound);
  }
  if (IsArgumentEvaluatedEarlier(*this, expr, frame)) {
    return ArgumentEvaluatedEarlier(*this, expr, frame);
  }
  return LowerAsPlaceImpl(*this, expr, frame);
}

auto ProcessLowerer::LowerIgnoredExpr(const hir::Expr& expr, WalkFrame frame)
    -> diag::Result<mir::Expr> {
  return LowerIgnoredExprImpl(*this, expr, frame);
}

auto ProcessLowerer::LowerAccessPath(const hir::Expr& expr, WalkFrame frame)
    -> diag::Result<AccessPath> {
  if (std::optional<mir::Expr> bound = BoundPlace(*this, expr, frame)) {
    return AccessPath{
        .owner = frame.Builder().Add(*std::move(bound)), .descent = {}};
  }
  return LowerAccessPathImpl(*this, expr, frame);
}

auto ProcessLowerer::LowerLhsExpr(const hir::Expr& expr, WalkFrame frame)
    -> diag::Result<AccessPath> {
  // A bound value is named where the body reaches it, so a reference formal
  // bound to it reaches that value (LRM 13.5.2, 16.14.6.1).
  if (std::optional<mir::Expr> bound = BoundPlace(*this, expr, frame)) {
    return AccessPath{
        .owner = frame.Builder().Add(*std::move(bound)), .descent = {}};
  }
  return LowerLhsExprImpl(*this, expr, frame);
}

auto StructuralScopeLowerer::LowerExpr(
    const hir::Expr& expr, WalkFrame frame) const -> diag::Result<mir::Expr> {
  return LowerExprImpl(*this, expr, frame);
}

auto StructuralScopeLowerer::LowerAsPlace(
    const hir::Expr& expr, WalkFrame frame) const -> diag::Result<mir::Expr> {
  return LowerAsPlaceImpl(*this, expr, frame);
}

auto StructuralScopeLowerer::LowerIgnoredExpr(
    const hir::Expr& expr, WalkFrame frame) const -> diag::Result<mir::Expr> {
  return LowerIgnoredExprImpl(*this, expr, frame);
}

auto StructuralScopeLowerer::LowerAccessPath(
    const hir::Expr& expr, WalkFrame frame) const -> diag::Result<AccessPath> {
  return LowerAccessPathImpl(*this, expr, frame);
}

auto StructuralScopeLowerer::LowerLhsExpr(
    const hir::Expr& expr, WalkFrame frame) const -> diag::Result<AccessPath> {
  return LowerLhsExprImpl(*this, expr, frame);
}

}  // namespace lyra::lowering::hir_to_mir

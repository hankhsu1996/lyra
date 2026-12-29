#include "lyra/lowering/hir_to_mir/class_code.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <format>
#include <iterator>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/class_decl.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/class_registry.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/published_covergroup.hpp"
#include "lyra/hir/static_property_id.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/access_summary.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/library_entry_body.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/callable_table.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/dispatch_table.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Whether `a` and `b` take the same parameters, the first as an object alike,
// and answer the same.
auto SameSignature(const mir::CallableCode& a, const mir::CallableCode& b)
    -> bool {
  if (a.params.size() != b.params.size() || a.result_type != b.result_type) {
    return false;
  }
  const bool a_takes_receiver = a.TakesReceiver();
  if (a_takes_receiver != b.TakesReceiver()) {
    return false;
  }
  for (std::size_t i = 0; i < a.params.size(); ++i) {
    const mir::TypeId a_type = a.locals.Get(a.params[i]).type;
    if (a_type != b.locals.Get(b.params[i]).type) {
      return false;
    }
  }
  return true;
}

// What `code` takes and answers, by type identity, for a report.
auto SignatureText(const mir::CallableCode& code) -> std::string {
  std::string text = code.TakesReceiver() ? "(receiver " : "(";
  for (const mir::LocalId param : code.params) {
    text += std::format("{} ", code.locals.Get(param).type.value);
  }
  return text + std::format(") -> {}", code.result_type.value);
}

}  // namespace

auto OperationPrototype(std::span<const mir::TypeId> params, mir::TypeId result)
    -> mir::CallableCode {
  mir::CallableCode prototype;
  for (const mir::TypeId type : params) {
    prototype.params.push_back(prototype.AddLocal(type));
  }
  prototype.result_type = result;
  return prototype;
}

namespace {

// What the code of a class's operation taking `params` and answering `result`
// is entered with, the first of the params being its object where `on_object`
// says it runs on one.
auto ClassOperation(
    std::span<const mir::TypeId> params, mir::TypeId result, bool on_object)
    -> mir::CallableCode {
  mir::CallableCode prototype = OperationPrototype(params, result);
  if (on_object) prototype.receiver = prototype.params.front();
  return prototype;
}

}  // namespace

// What a construction of `cls` takes after the object: the formals the source
// declared, where to report what it reads, and, for a constructor of the tool's
// own text, where the construction was written, last.
auto ClassConstructorPrototype(UnitLowerer& unit_lowerer, hir::ClassId cls)
    -> mir::CallableCode {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  std::vector<mir::TypeId> params{
      unit_lowerer.SelfPointerTo(unit_lowerer.ClassIdentity(cls))};
  for (const CalleeFormal& formal : ConstructorFormalsOf(unit_lowerer, cls)) {
    if (const std::optional<mir::TypeId> type =
            ParamTypeOf(unit, formal.type, formal.direction)) {
      params.push_back(*type);
    }
  }
  params.push_back(unit.builtins.access_report_ptr);
  const bool track_caller = unit_lowerer.Hir()
                                .classes.Declaration(cls)
                                .constructor->interface.track_caller;
  if (track_caller) {
    params.push_back(unit.builtins.source_location);
  }
  mir::CallableCode prototype =
      ClassOperation(params, unit.builtins.void_type, true);
  if (track_caller) {
    prototype.caller_location = prototype.params.back();
  }
  return prototype;
}

auto CallableFormOf(const hir::MethodDispatch& dispatch) -> CallableForm {
  return std::visit(
      Overloaded{
          [](const hir::TypeAssociated&) {
            return CallableForm::kTypeAssociated;
          },
          [](const hir::NotVirtual&) { return CallableForm::kInstanceMember; },
          [](const hir::IntroducesVirtual&) {
            return CallableForm::kInstanceMember;
          },
          [](const hir::OverridesVirtual&) {
            return CallableForm::kInstanceMember;
          }},
      dispatch);
}

auto ClassMethodPrototype(
    UnitLowerer& unit_lowerer, hir::ClassId cls, hir::MethodId method)
    -> mir::CallableCode {
  const hir::DeclaredMethod& stated =
      unit_lowerer.Hir().classes.Declaration(cls).methods.Get(method);
  const mir::TypeId object =
      unit_lowerer.SelfPointerTo(unit_lowerer.ClassIdentity(cls));
  const mir::CallableCode taken =
      PrototypeOf(unit_lowerer, stated.prototype, object);
  const CallableForm form = CallableFormOf(stated.dispatch);
  std::vector<mir::TypeId> params;
  switch (form) {
    case CallableForm::kInstanceMember:
      params = {object};
      break;
    // A method of a class of instances that runs on no object is handed the
    // run-time class it runs for; one of any other class is handed nothing.
    case CallableForm::kTypeAssociated:
      if (unit_lowerer.Hir().classes.Declaration(cls).of_instances) {
        params = {mir::RunTimeClassPointer(unit_lowerer.Unit().types)};
      }
      break;
    case CallableForm::kRecordsDeclaringInstance:
      throw InternalError(
          "ClassMethodPrototype: a method of a class records a covergroup's "
          "instance -- please report this as a bug");
  }
  for (const mir::LocalId param : taken.ParamsAfterReceiver()) {
    params.push_back(taken.locals.Get(param).type);
  }
  mir::CallableCode prototype = ClassOperation(
      params, taken.result_type, form != CallableForm::kTypeAssociated);
  // The method reports where it was called exactly where its declaration
  // does, and is handed that location in the same position.
  if (taken.caller_location.has_value()) {
    prototype.caller_location = prototype.params.back();
  }
  return prototype;
}

auto ClassHookPrototype(
    UnitLowerer& unit_lowerer, hir::ClassId cls,
    support::LibraryCallback callback) -> mir::CallableCode {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::TypeId object =
      unit_lowerer.SelfPointerTo(unit_lowerer.ClassIdentity(cls));
  const mir::TypeId problem = *ConstraintProblemParamTypeOf(
      unit, hir::SubroutineKind::kConstraintBlock);
  switch (callback) {
    case support::LibraryCallback::kClassConstrain:
      return ClassOperation(
          std::array{object, problem}, unit.builtins.void_type, true);
    // No statement of the design makes these calls, so what fails in one is
    // reported where the call of `randomize()` was written, which they are
    // handed last.
    case support::LibraryCallback::kClassRandVariables:
    case support::LibraryCallback::kClassRandObjects: {
      mir::CallableCode prototype = ClassOperation(
          std::array{object, problem, unit.builtins.source_location},
          unit.builtins.void_type, true);
      prototype.caller_location = prototype.params.back();
      return prototype;
    }
    case support::LibraryCallback::kClassPreRandomize:
    case support::LibraryCallback::kClassPostRandomize:
    case support::LibraryCallback::kClassKeepSampled:
      return ClassOperation(std::array{object}, unit.builtins.void_type, true);
    // A copy is handed where the handle to the object it makes goes, a handle
    // of whatever class as the library holds one, and where the copy was
    // written, last.
    case support::LibraryCallback::kClassClone: {
      mir::CallableCode prototype = ClassOperation(
          std::array{
              object,
              mir::BorrowedPointerTo(
                  unit.types, mir::ObjectRootHandle(unit.types),
                  support::Mutability::kMutable),
              unit.builtins.source_location},
          unit.builtins.void_type, true);
      prototype.caller_location = prototype.params.back();
      return prototype;
    }
    case support::LibraryCallback::kScopeBindChildPorts:
    case support::LibraryCallback::kScopeResolve:
    case support::LibraryCallback::kScopeInitialize:
    case support::LibraryCallback::kScopeCreateProcesses:
      break;
  }
  throw InternalError(
      "ClassHookPrototype: a class answers only what the library asks of an "
      "object of it -- please report this as a bug");
}

auto RunTimeClassOperationPrototype(const mir::CompilationUnit& unit)
    -> mir::CallableCode {
  return ClassOperation(
      std::array{mir::RunTimeClassPointer(unit.types)}, unit.builtins.void_type,
      false);
}

auto ClassRunTimeClassPrototype(
    const mir::CompilationUnit& unit, mir::TypeId self_pointer_type)
    -> mir::CallableCode {
  return ClassOperation(
      std::array{self_pointer_type}, mir::RunTimeClassPointer(unit.types),
      true);
}

auto ClassDeclaringInstanceRecorderPrototype(
    const mir::CompilationUnit& unit, mir::TypeId self_pointer_type,
    mir::TypeId instance) -> mir::CallableCode {
  return ClassOperation(
      std::array{self_pointer_type, instance}, unit.builtins.void_type, true);
}

auto ClassCopyAssignmentPrototype(
    const mir::CompilationUnit& unit, mir::TypeId self_pointer_type)
    -> mir::CallableCode {
  return ClassOperation(
      std::array{self_pointer_type, self_pointer_type}, unit.builtins.void_type,
      true);
}

auto RunTimeClassBody(
    const mir::CompilationUnit& unit, mir::TypeId self_pointer_type,
    const mir::ClassFieldTarget& member) -> mir::CallableCode {
  mir::CallableCode code = ClassRunTimeClassPrototype(unit, self_pointer_type);
  code.body.emplace();
  const mir::LocalId self = *code.receiver;
  mir::Builder block(code.Body(), source::SpanId{});
  block.AppendStmt(
      mir::ReturnStmt{
          .value = block.Read(BuildRunTimeClassMember(
              unit, block, block.ReadLocal(self, self_pointer_type), member))});
  return code;
}

auto PropertyInitializerBody(const UnitLowerer& unit_lowerer, hir::TypeId type)
    -> mir::CallableCode {
  mir::CallableCode code =
      ClassOperation({}, unit_lowerer.TranslateType(type), false);
  code.body.emplace();
  mir::Builder block(code.Body(), source::SpanId{});
  block.AppendStmt(
      mir::ReturnStmt{
          .value =
              block.Add(BuildDefaultValueFromHir(unit_lowerer, block, type))});
  return code;
}

auto StaticsClassFromDeclaration(
    const UnitLowerer& unit_lowerer, hir::ClassId cls,
    std::optional<std::string> defining_unit) -> mir::Class {
  const hir::ClassDeclaration& declared =
      unit_lowerer.Hir().classes.Declaration(cls);
  const mir::ClassId id = unit_lowerer.StaticsClassOf(cls);
  mir::Class stated{};
  stated.defining_unit = std::move(defining_unit);
  stated.identity = support::Extended(
      unit_lowerer.Hir().classes.PathOf(cls), support::StaticsStep{});
  // Each run-time class holds one object of it, or of a class extending it, and
  // the run keeps every run-time class to its end, so the static properties in
  // it last the whole run (LRM 8.9).
  stated.base = mir::ClassRef{
      mir::ObjectRootRef{.lifetime = support::ObjectLifetime::kStatic}};
  stated.self_pointer_type = unit_lowerer.SelfPointerTo(id);
  for (const hir::StaticPropertyId property :
       declared.static_properties.Ids()) {
    stated.fields.Add(
        mir::FieldDecl{
            .type = unit_lowerer.StaticCellTypeOf(
                hir::ClassStaticPropertyTarget{
                    .owner = cls, .prop = property})});
  }
  return stated;
}

namespace {

// Defines `stated` as `id`, with a construction that leaves every cell as its
// type starts, for the completion making the object to install.
void DefineWithEmptyConstruction(
    mir::CompilationUnit& unit, mir::ClassId id, mir::Class stated) {
  mir::CallableCode constructor = mir::CallableCode::Defined(source::SpanId{});
  const mir::LocalId self = constructor.AddLocal(stated.self_pointer_type);
  constructor.params = {self};
  constructor.receiver = self;
  constructor.result_type = unit.builtins.void_type;
  unit.AddClassConstructor(id, std::move(constructor));
  unit.DefineClass(id, std::move(stated));
}

}  // namespace

void DefineStaticsClass(UnitLowerer& unit_lowerer, hir::ClassId cls) {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::ClassId id = unit_lowerer.StaticsClassOf(cls);
  if (unit.classes.IsDefined(id)) {
    return;
  }
  DefineWithEmptyConstruction(
      unit, id, StaticsClassFromDeclaration(unit_lowerer, cls, std::nullopt));
}

void DefineOwnStaticsClass(
    UnitLowerer& unit_lowerer, hir::ClassId cls, mir::ClassId id,
    base::Arena<mir::FieldDecl, mir::FieldId> kept) {
  mir::Class stated{};
  stated.identity = unit_lowerer.NameUnnamedClass();
  stated.base = mir::ClassRef{unit_lowerer.StaticsClassOf(cls)};
  stated.is_final = true;
  stated.self_pointer_type = unit_lowerer.SelfPointerTo(id);
  stated.fields = std::move(kept);
  DefineWithEmptyConstruction(unit_lowerer.Unit(), id, std::move(stated));
}

auto SlotPrototype(const mir::CallableCode& operation, mir::TypeId self)
    -> mir::CallableCode {
  mir::CallableCode prototype;
  const mir::LocalId receiver = prototype.AddLocal(self);
  prototype.params.push_back(receiver);
  prototype.receiver = receiver;
  for (const mir::LocalId param : operation.params) {
    prototype.params.push_back(
        prototype.AddLocal(operation.locals.Get(param).type));
    // The slot reports at its caller exactly where the operation does, and
    // is handed that location in the same position.
    if (operation.caller_location == param) {
      prototype.caller_location = prototype.params.back();
    }
  }
  prototype.result_type = operation.result_type;
  return prototype;
}

namespace {

// The entry of `operation_of`, of the form `form`, into the code the body
// realizing the scope `published` compiled for it: a call, on the instance
// `instance_of` reaches from the entry's parameters, of the slot that code
// overrides. What it accesses is what that code does, so it is a trampoline
// into it, found where the entry is entered.
template <typename InstanceOf>
auto EntryThrough(
    UnitLowerer& unit_lowerer, mir::CallableId operation_of, CallableForm form,
    mir::ClassId published, const InstanceOf& instance_of)
    -> mir::CallableCode {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::CallableCode& operation =
      unit_lowerer.ClassCodePrototypeOf(published, operation_of);
  const mir::CallableId slot =
      unit_lowerer.ClassCodeSlotOf(published, operation_of);
  mir::CallableCode entry = mir::CallableCode::Defined(source::SpanId{});
  for (const mir::LocalId param : operation.params) {
    entry.params.push_back(entry.AddLocal(operation.locals.Get(param).type));
    // An operation reporting at its caller is entered through an entry that
    // does the same: what the entry was handed is what the operation is
    // handed, which the call it makes states as its own location.
    if (operation.caller_location == param) {
      entry.caller_location = entry.params.back();
    }
  }
  if (operation.TakesReceiver()) entry.receiver = entry.params.front();
  entry.result_type = operation.result_type;
  mir::Builder block(entry.Body(), source::SpanId{});
  const auto read = [&](mir::LocalId param) {
    return block.ReadLocal(param, entry.locals.Get(param).type);
  };
  const mir::ExprId handed = instance_of(block, entry, read);
  std::vector<mir::ExprId> arguments;
  arguments.reserve(entry.params.size());
  for (const mir::LocalId param : entry.params) {
    if (entry.caller_location != param) {
      arguments.push_back(read(param));
    }
  }
  const mir::ExprId call = block.Add(
      mir::MakeCallExpr(
          mir::Virtual{
              .receiver = BuildObjectDeref(
                  unit, block,
                  ObjectAs(
                      block, handed, unit_lowerer.SelfPointerTo(published))),
              .slot = mir::VirtualSlot{.introduced_by = slot}},
          std::move(arguments), entry.result_type));
  CompleteWith(unit, block, call, entry.result_type);
  switch (form) {
    // What a covergroup's construction is entered with is no call's to name.
    case CallableForm::kRecordsDeclaringInstance:
      break;
    case CallableForm::kTypeAssociated:
    case CallableForm::kInstanceMember: {
      const std::vector<mir::CallableId> introduced =
          mir::IntroducedBehaviors(unit, published);
      unit.DefineStaticData(
          mir::CallableAccesses{.callable = operation_of},
          TrampolineSummary(
              unit,
              LocationOf(unit, entry.Body(), handed, entry.params.front()),
              static_cast<std::uint32_t>(std::ranges::distance(
                  introduced.begin(), std::ranges::find(introduced, slot)))));
      break;
    }
  }
  return entry;
}

// What an entry of the form `form` reads first of what an object records: the
// member of the object it runs on, or, for the body recording it, what that
// body is handed after the object, and, for one on no object, what it is
// handed first.
template <typename Read, typename MemberOf>
auto RecordedFor(
    CallableForm form, const mir::CallableCode& entry, const Read& read,
    const MemberOf& member_of) -> mir::ExprId {
  switch (form) {
    case CallableForm::kRecordsDeclaringInstance:
      return read(entry.params[1]);
    case CallableForm::kTypeAssociated:
      return read(entry.params.front());
    case CallableForm::kInstanceMember:
      return member_of(read(*entry.receiver));
  }
  throw InternalError("RecordedFor: unknown CallableForm");
}

}  // namespace

auto EntryOf(
    UnitLowerer& unit_lowerer,
    const std::optional<RunTimeClassThroughMember>& recorded,
    mir::CallableId operation_of, CallableForm form, mir::ClassId published)
    -> mir::CallableCode {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  // The code is that of the first instance the run-time class is applied to.
  // An object records the one it was made of, so a method finds its own class's
  // at that class's super depth in it.
  return EntryThrough(
      unit_lowerer, operation_of, form, published,
      [&](mir::Builder block, const mir::CallableCode& entry,
          const auto& read) {
        const mir::ExprId run_time_class =
            RecordedFor(form, entry, read, [&](mir::ExprId object) {
              if (!recorded.has_value()) {
                throw InternalError(
                    "EntryOf: an object is read for the run-time class of a "
                    "class that records none -- please report this as a bug");
              }
              return BuildPrimarySuperOfObject(
                  unit, block, object, recorded->member, recorded->super_depth);
            });
        return BuildRunTimeClassInstance(
            unit, block, run_time_class, hir::kDeclaringInstancePosition);
      });
}

auto EntryOf(
    UnitLowerer& unit_lowerer, const DeclaringInstance& instance,
    mir::CallableId operation_of, CallableForm form, mir::ClassId published)
    -> mir::CallableCode {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::ClassId id = mir::DeclaringClassOf(unit, operation_of);
  return EntryThrough(
      unit_lowerer, operation_of, form, published,
      [&](mir::Builder block, const mir::CallableCode& entry,
          const auto& read) {
        return RecordedFor(form, entry, read, [&](mir::ExprId object) {
          return block.Read(block.Add(
              mir::MakeFieldAccessExpr(
                  BuildObjectDeref(unit, block, object),
                  mir::ClassFieldTarget{.owner = id, .slot = instance.member},
                  instance.type)));
        });
      });
}

auto StateClassFromDeclaration(UnitLowerer& unit_lowerer, hir::ClassId cls)
    -> mir::Class {
  const hir::ClassRegistry& classes = unit_lowerer.Hir().classes;
  const hir::ClassDeclaration& declared = classes.Declaration(cls);
  const mir::ClassId id = unit_lowerer.ClassIdentity(cls);

  if (!declared.of_instances) {
    throw InternalError(
        "StateClassFromDeclaration: a class stated in the body of a scope is "
        "a type of no instance -- please report this as a bug");
  }
  mir::Class stated{};
  stated.identity = classes.PathOf(cls);
  stated.self_pointer_type = unit_lowerer.SelfPointerTo(id);
  unit_lowerer.StateDeclaredLayout(cls, stated);
  // An interface class has no object to record its run-time class in, and
  // none of its entries runs on one (LRM 8.26).
  const std::optional<RunTimeClassThroughMember> recorded =
      RecordsRunTimeClass(declared)
          ? std::optional(unit_lowerer.RunTimeClassMemberOf(cls))
          : std::nullopt;
  stated.conforming = unit_lowerer.ConformanceOf(cls);
  // Only a class a scope declares has code in the body realizing its scope.
  const auto entry = [&](mir::CallableId operation_of, CallableForm form) {
    return EntryOf(
        unit_lowerer, recorded, operation_of, form,
        unit_lowerer.PublishedClassOf(*declared.instance_scope));
  };

  // Every callable the class has sits at the identity the class took for it.
  const ClassCallables& callables = unit_lowerer.ClassCallablesOf(cls);
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  // Each method at its position, under its name or, for the one making a
  // covergroup the class embeds, under that covergroup's (LRM 19.4.1). One the
  // declaration leaves pure has no code anywhere (LRM 8.21) and states only
  // what its definitions take.
  for (const hir::MethodId method : declared.methods.Ids()) {
    const hir::DeclaredMethod& stated_method = declared.methods.Get(method);
    const mir::CallableId callable =
        unit_lowerer.ClassMethodCallable(id, method);
    stated.named_callables.push_back(
        mir::NamedCallable{
            .name = stated_method.makes.has_value()
                        ? hir::CovergroupFactoryName(
                              unit_lowerer.Hir().covergroups.PathOf(
                                  *stated_method.makes))
                        : stated_method.prototype.name,
            .body = callable});
    unit.StateClassCallable(
        callable,
        unit_lowerer.DispatchRoleOf(
            hir::ClassMethodTarget{.owner = cls, .method = method}),
        hir::IsLeftAbstract(stated_method.dispatch)
            ? PrototypeOf(
                  unit_lowerer, stated_method.prototype,
                  stated.self_pointer_type)
            : entry(callable, CallableFormOf(stated_method.dispatch)));
  }
  // What `randomize()` and a shallow copy ask of the class (LRM 18.6, 8.12),
  // the form a waited evaluation calls of each function (LRM 9.4.2) and the
  // form a constant function call runs (LRM 13.4.3), what a property begins
  // with, the run-time class an object of it was made of (LRM 6.22, 8.25),
  // where the class declares the member recording it, and what the run does to
  // each run-time class of it.
  const auto define = [&](mir::CallableId callable, mir::CallableCode code) {
    unit.StateCallable(callable, std::move(code));
  };
  const auto define_entry = [&](mir::CallableId callable, CallableForm form) {
    define(callable, entry(callable, form));
  };
  if (callables.hooks.has_value()) {
    for (const auto& [body, callback] : callables.hooks->Callbacks()) {
      stated.library_callbacks.emplace(callback, body);
      define_entry(body, CallableForm::kInstanceMember);
    }
    stated.copy_assignment = callables.hooks->copy_assignment;
    define_entry(
        callables.hooks->copy_assignment, CallableForm::kInstanceMember);
  }
  for (const auto& [method, form] : callables.reporting_forms) {
    define_entry(form, CallableFormOf(declared.methods.Get(method).dispatch));
  }
  for (const auto& [method, form] : callables.constant_forms) {
    define_entry(form, CallableFormOf(declared.methods.Get(method).dispatch));
  }
  for (const auto& [property, initializer] : callables.property_initializers) {
    define(
        initializer, PropertyInitializerBody(
                         unit_lowerer, declared.properties.Get(property).type));
  }
  if (DeclaresRunTimeClassMember(classes, declared)) {
    const mir::CallableId getter = unit_lowerer.RunTimeClassGetterOf(id);
    stated.run_time_class = getter;
    define(
        getter,
        RunTimeClassBody(unit, stated.self_pointer_type, recorded->member));
  }
  if (const std::optional<mir::CallableId> link = callables.link) {
    stated.link = *link;
    define_entry(*link, CallableForm::kTypeAssociated);
  }
  if (const std::optional<mir::CallableId> initialize = callables.initialize) {
    stated.initialize = *initialize;
    define_entry(*initialize, CallableForm::kTypeAssociated);
  }
  if (declared.constructor.has_value()) {
    define_entry(
        unit_lowerer.ClassConstructor(id), CallableForm::kInstanceMember);
  }
  return stated;
}

void DefineCompiledClass(
    UnitLowerer& unit_lowerer, mir::ClassId id, mir::Class cls,
    CompiledClassCode compiled) {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  if (unit.classes.IsDefined(id)) {
    return;
  }
  // The part each callable takes in dispatch its class stated when it took
  // it, so only the code is left to state.
  for (auto& [callable, code] : compiled.callables) {
    unit.StateCallable(callable, std::move(code));
  }
  for (auto& [callable, accesses] : compiled.accesses) {
    unit.DefineStaticData(
        mir::CallableAccesses{.callable = callable}, std::move(accesses));
  }
  unit.DefineClass(id, std::move(cls));
}

void MoveCodeIntoBody(
    UnitLowerer& unit_lowerer, mir::ClassId id, CompiledClassCode compiled,
    const WalkFrame& declaring_frame, mir::ClassId published) {
  const mir::Class& body = *declaring_frame.current_class.cls;
  const mir::ClassId body_id = declaring_frame.current_class.id;
  const auto move_into_body = [&](mir::CallableId operation_of,
                                  mir::CallableCode code) {
    // What every override takes was read off the class's declaration, so the
    // code this body compiled has to take and answer what that states.
    const mir::CallableCode& operation =
        unit_lowerer.ClassCodePrototypeOf(published, operation_of);
    if (!SameSignature(code, operation)) {
      const std::string code_text = SignatureText(code);
      const std::string operation_text = SignatureText(operation);
      throw InternalError(
          std::format(
              "MoveCodeIntoBody: the code a body compiled for callable {} of "
              "class {} takes {} where the class's declaration states {} -- "
              "please report this as a bug",
              operation_of.value, id.value, code_text, operation_text));
    }
    const mir::LocalId self = code.AddLocal(body.self_pointer_type);
    code.params.insert(code.params.begin(), self);
    code.receiver = self;
    const mir::CallableId landed = unit_lowerer.Unit().AddClassCallable(
        body_id,
        mir::OverridesVirtualSlot{
            .overridden =
                mir::VirtualSlot{
                    .introduced_by =
                        unit_lowerer.ClassCodeSlotOf(published, operation_of)}},
        std::move(code));
    if (const auto accesses = compiled.accesses.find(operation_of);
        accesses != compiled.accesses.end()) {
      unit_lowerer.Unit().DefineStaticData(
          mir::CallableAccesses{.callable = landed},
          std::move(accesses->second));
    }
  };

  // A copy, since moving code into the body takes callables of the unit.
  const mir::DeclaredCallables declared = unit_lowerer.Unit().CallablesOf(id);
  if (declared.constructor.has_value()) {
    if (const auto at = compiled.callables.find(*declared.constructor);
        at != compiled.callables.end()) {
      move_into_body(*declared.constructor, std::move(at->second));
    }
  }
  for (const mir::CallableId callable : declared.callables) {
    const auto at = compiled.callables.find(callable);
    if (at != compiled.callables.end() && at->second.body.has_value()) {
      move_into_body(callable, std::move(at->second));
    }
  }
}

}  // namespace lyra::lowering::hir_to_mir

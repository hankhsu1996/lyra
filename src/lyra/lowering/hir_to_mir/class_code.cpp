#include "lyra/lowering/hir_to_mir/class_code.hpp"

#include <array>
#include <cstddef>
#include <format>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/class_registry.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/instance_position.hpp"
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
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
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
auto EnteredWith(
    std::span<const mir::TypeId> params, mir::TypeId result, bool on_object)
    -> mir::CallableCode {
  mir::CallableCode prototype = OperationPrototype(params, result);
  if (on_object) prototype.receiver = prototype.params.front();
  return prototype;
}

}  // namespace

// After the object a construction takes the formals the source declared, where
// to report what it reads, and, for a constructor of the tool's own text,
// where the construction was written, last.
auto ConstructorPrototype(
    UnitLowerer& unit_lowerer, const hir::CalleeInterface& interface,
    mir::TypeId object) -> mir::CallableCode {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  std::vector<mir::TypeId> params{object};
  for (const CalleeFormal& formal : CalleeFormalsOf(unit_lowerer, interface)) {
    if (const std::optional<mir::TypeId> type =
            ParamTypeOf(unit, formal.type, formal.direction)) {
      params.push_back(*type);
    }
  }
  params.push_back(unit.builtins.access_report_ptr);
  if (interface.track_caller) {
    params.push_back(unit.builtins.source_location);
  }
  mir::CallableCode prototype =
      EnteredWith(params, unit.builtins.void_type, true);
  if (interface.track_caller) {
    prototype.caller_location = prototype.params.back();
  }
  return prototype;
}

auto ClassConstructorPrototype(UnitLowerer& unit_lowerer, hir::ClassId cls)
    -> mir::CallableCode {
  return ConstructorPrototype(
      unit_lowerer,
      unit_lowerer.Hir().classes.Declaration(cls).constructor->interface,
      unit_lowerer.SelfPointerTo(unit_lowerer.ClassIdentity(cls)));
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
    // A method that runs on no object is handed the run-time class it runs for,
    // where its class has any, and nothing otherwise.
    case CallableForm::kTypeAssociated:
      if (hir::HasRunTimeClass(unit_lowerer.Hir().classes.Declaration(cls))) {
        params = {mir::RunTimeClassPointer(unit_lowerer.Unit().types)};
      }
      break;
    case CallableForm::kRecordsDeclarer:
      throw InternalError(
          "ClassMethodPrototype: a method of a class records what declares a "
          "covergroup -- please report this as a bug");
  }
  for (const mir::LocalId param : taken.ParamsAfterReceiver()) {
    params.push_back(taken.locals.Get(param).type);
  }
  mir::CallableCode prototype = EnteredWith(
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
      return EnteredWith(
          std::array{object, problem}, unit.builtins.void_type, true);
    // No statement of the design makes these calls, so what fails in one is
    // reported where the call of `randomize()` was written, which they are
    // handed last.
    case support::LibraryCallback::kClassRandVariables:
    case support::LibraryCallback::kClassRandObjects: {
      mir::CallableCode prototype = EnteredWith(
          std::array{object, problem, unit.builtins.source_location},
          unit.builtins.void_type, true);
      prototype.caller_location = prototype.params.back();
      return prototype;
    }
    case support::LibraryCallback::kClassPreRandomize:
    case support::LibraryCallback::kClassPostRandomize:
    case support::LibraryCallback::kClassKeepSampled:
      return EnteredWith(std::array{object}, unit.builtins.void_type, true);
    // A copy is handed where the handle to the object it makes goes, a handle
    // of whatever class as the library holds one, and where the copy was
    // written, last.
    case support::LibraryCallback::kClassClone: {
      mir::CallableCode prototype = EnteredWith(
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
  return EnteredWith(
      std::array{mir::RunTimeClassPointer(unit.types)}, unit.builtins.void_type,
      false);
}

auto ClassDeclarerRecorderPrototype(
    const mir::CompilationUnit& unit, mir::TypeId self_pointer_type,
    mir::TypeId declarer) -> mir::CallableCode {
  return EnteredWith(
      std::array{self_pointer_type, declarer}, unit.builtins.void_type, true);
}

auto ClassCopyAssignmentPrototype(
    const mir::CompilationUnit& unit, mir::TypeId self_pointer_type)
    -> mir::CallableCode {
  return EnteredWith(
      std::array{self_pointer_type, self_pointer_type}, unit.builtins.void_type,
      true);
}

auto PropertyInitializerBody(const UnitLowerer& unit_lowerer, hir::TypeId type)
    -> mir::CallableCode {
  mir::CallableCode code =
      EnteredWith({}, unit_lowerer.TranslateType(type), false);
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
    std::optional<std::string> defining_unit,
    std::optional<std::string> specialization) -> mir::Class {
  const hir::ClassDeclaration& declared =
      unit_lowerer.Hir().classes.Declaration(cls);
  const mir::ClassId id = unit_lowerer.StaticsClassOf(cls);
  mir::Class stated{};
  stated.defining_unit = std::move(defining_unit);
  stated.specialization = std::move(specialization);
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
  mir::Class stated = StaticsClassFromDeclaration(
      unit_lowerer, cls, std::nullopt, std::nullopt);
  for (const ClassCodeSlot& code : unit_lowerer.ClassCodeIntroducedBy(id)) {
    unit.StateCallable(
        code.slot, SlotPrototype(code.operation, stated.self_pointer_type));
    stated.named_callables.push_back(
        mir::NamedCallable{.name = code.name, .body = code.slot});
  }
  DefineWithEmptyConstruction(unit, id, std::move(stated));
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

// The entry of `operation_of`, of the form `form`, into the code one body
// compiled for it: a thunk calling the slot `introducer` introduced for it, on
// the object `holder_of` reaches from the entry's parameters, whose class
// answers the slot with that code. What it accesses is what that code does, so
// it is a trampoline into it, found where the entry is entered.
template <typename HolderOf>
auto EntryThrough(
    UnitLowerer& unit_lowerer, mir::CallableId operation_of, CallableForm form,
    mir::ClassId introducer, const HolderOf& holder_of) -> mir::CallableCode {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const ClassCodeSlot& code =
      unit_lowerer.ClassCodeSlotOf(introducer, operation_of);
  const mir::CallableCode& operation = code.operation;
  const mir::CallableId slot = code.slot;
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
  entry.is_thunk = true;
  mir::Builder block(entry.Body(), source::SpanId{});
  const auto read = [&](mir::LocalId param) {
    return block.ReadLocal(param, entry.locals.Get(param).type);
  };
  const mir::ExprId holder = holder_of(block, entry, read);
  const mir::ExprId call = block.Add(
      mir::MakeCallExpr(
          mir::Virtual{
              .receiver = BuildObjectDeref(
                  unit, block,
                  ObjectAs(
                      block, holder, unit_lowerer.SelfPointerTo(introducer))),
              .slot = mir::VirtualSlot{.introduced_by = slot}},
          ArgumentsHandedOn(unit, block, entry, entry.params),
          entry.result_type));
  AnswerWithCall(unit, block, call, entry.result_type);
  switch (form) {
    // What a covergroup's construction is entered with is no call's to name.
    case CallableForm::kRecordsDeclarer:
      break;
    case CallableForm::kTypeAssociated:
    case CallableForm::kInstanceMember:
      unit.DefineStaticData(
          mir::CallableAccesses{.callable = operation_of},
          TrampolineSummary(
              unit,
              LocationOf(unit, entry.Body(), holder, entry.params.front()),
              mir::IntroducedPosition(
                  unit, mir::VirtualSlot{.introduced_by = slot})));
      break;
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
    case CallableForm::kRecordsDeclarer:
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
    UnitLowerer& unit_lowerer, hir::ClassId cls, mir::CallableId operation_of,
    CallableForm form) -> mir::CallableCode {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const bool of_instance =
      unit_lowerer.Hir().classes.Declaration(cls).instance_scope.has_value();
  return EntryThrough(
      unit_lowerer, operation_of, form, unit_lowerer.ClassCodeIntroducerOf(cls),
      [&](mir::Builder block, const mir::CallableCode& entry,
          const auto& read) {
        // An object records the run-time class it was made of, so a method
        // finds its own class's at that class's super depth in it.
        const mir::ExprId run_time_class =
            RecordedFor(form, entry, read, [&](mir::ExprId object) {
              const RunTimeClassThroughMember recorded =
                  unit_lowerer.RunTimeClassMemberOf(cls);
              return BuildPrimarySuperOfObject(
                  unit, block, object, recorded.member, recorded.super_depth);
            });
        return of_instance
                   ? BuildRunTimeClassInstance(
                         unit, block, run_time_class,
                         hir::kDeclaringInstancePosition)
                   : BuildRunTimeClassStatics(unit, block, run_time_class);
      });
}

auto EntryOf(
    UnitLowerer& unit_lowerer, const Declarer& declarer,
    mir::CallableId operation_of, CallableForm form, mir::ClassId introducer)
    -> mir::CallableCode {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::ClassId id = mir::DeclaringClassOf(unit, operation_of);
  return EntryThrough(
      unit_lowerer, operation_of, form, introducer,
      [&](mir::Builder block, const mir::CallableCode& entry,
          const auto& read) -> mir::ExprId {
        const mir::ExprId recorded =
            RecordedFor(form, entry, read, [&](mir::ExprId object) {
              return block.Read(block.Add(
                  mir::MakeFieldAccessExpr(
                      BuildObjectDeref(unit, block, object),
                      mir::ClassFieldTarget{
                          .owner = id, .slot = declarer.member},
                      declarer.type)));
            });
        switch (declarer.kind) {
          case DeclarerKind::kInstance:
            return recorded;
          case DeclarerKind::kRunTimeClass:
            return BuildRunTimeClassStatics(unit, block, recorded);
        }
        throw InternalError("EntryOf: unknown DeclarerKind");
      });
}

auto StateClassFromDeclaration(UnitLowerer& unit_lowerer, hir::ClassId cls)
    -> mir::Class {
  const hir::ClassRegistry& classes = unit_lowerer.Hir().classes;
  const hir::ClassDeclaration& declared = classes.Declaration(cls);
  const mir::ClassId id = unit_lowerer.ClassIdentity(cls);

  if (!hir::HasRunTimeClass(declared)) {
    throw InternalError(
        "StateClassFromDeclaration: a class whose code is held apart from it "
        "has no run-time class to reach that code through -- please report "
        "this as a bug");
  }
  mir::Class stated{};
  stated.identity = classes.PathOf(cls);
  stated.self_pointer_type = unit_lowerer.SelfPointerTo(id);
  unit_lowerer.StateDeclaredLayout(cls, stated);
  stated.conforming = unit_lowerer.ConformanceOf(cls);
  const auto entry = [&](mir::CallableId operation_of, CallableForm form) {
    return EntryOf(unit_lowerer, cls, operation_of, form);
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
  // with, and what the run does to each run-time class of it (LRM 6.22, 8.25).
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
  stated.link = callables.link;
  stated.prepare = callables.prepare;
  stated.initialize = callables.initialize;
  stated.activate = callables.activate;
  const auto define_run_time_class_entry =
      [&](const std::optional<mir::CallableId>& callable) {
        if (callable.has_value()) {
          define_entry(*callable, CallableForm::kTypeAssociated);
        }
      };
  define_run_time_class_entry(callables.link);
  define_run_time_class_entry(callables.prepare);
  define_run_time_class_entry(callables.initialize);
  define_run_time_class_entry(callables.activate);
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
    mir::ClassId body, mir::ClassId introducer) {
  const auto move_into_body = [&](mir::CallableId operation_of,
                                  mir::CallableCode code) {
    // What every override takes was read off the class's declaration, so the
    // code this body compiled has to take and answer what that states.
    const ClassCodeSlot& introduced =
        unit_lowerer.ClassCodeSlotOf(introducer, operation_of);
    if (!SameSignature(code, introduced.operation)) {
      const std::string code_text = SignatureText(code);
      const std::string operation_text = SignatureText(introduced.operation);
      throw InternalError(
          std::format(
              "MoveCodeIntoBody: the code a body compiled for callable {} of "
              "class {} takes {} where the class's declaration states {} -- "
              "please report this as a bug",
              operation_of.value, id.value, code_text, operation_text));
    }
    const mir::LocalId self = code.AddLocal(unit_lowerer.SelfPointerTo(body));
    code.params.insert(code.params.begin(), self);
    code.receiver = self;
    const mir::CallableId landed = unit_lowerer.Unit().AddClassCallable(
        body,
        mir::OverridesVirtualSlot{
            .overridden = mir::VirtualSlot{.introduced_by = introduced.slot}},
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

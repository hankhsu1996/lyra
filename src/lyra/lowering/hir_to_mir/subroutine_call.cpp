#include "lyra/lowering/hir_to_mir/subroutine_call.hpp"

#include <algorithm>
#include <cstddef>
#include <expected>
#include <functional>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/class_registry.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/foreign_import.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/resolved_method.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_id.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/class_code.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/equivalence_identity.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/saved_values.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/passing.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/synthesized_function.hpp"
#include "lyra/lowering/hir_to_mir/unit_object_access.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/dpi_abi.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The object of the caller's own scope, reached through this unit's own layout.
struct OwnScopeReceiver {};

// The run-time class a callee that dispatches on nothing is handed: a
// receiver-less callable of a class with run-time classes reaches what the one
// it runs for keeps, and has no object to reach it through (LRM 6.22, 8.10,
// 8.25).
struct RunTimeClassArgument {
  hir::RunTimeClassReach reach;
};

// The object the source named a method on (LRM 8.6), `this` where it named
// none.
struct CalledObject {
  hir::ExprId receiver;
};

// An object across an instance boundary, reached through an endpoint sealed at
// elaboration. The endpoint holds the pointer, so the value is read straight
// off it and reaching the object traverses nothing.
struct SealedObject {
  hir::RoutedObjectRef reference;
};

// An interface instance reached through a virtual interface (LRM 25.9) -- the
// one it holds, or one declared inside that -- which is evaluated when the call
// runs and fails the simulation when the handle is null.
struct HeldInterface {
  hir::InterfaceInstanceAccessExpr access;
};

// Where a callee's first parameter comes from, when it is one the source wrote
// no expression for. It is named by its origin rather than carried as a value:
// what it evaluates to depends on the block the call is finally emitted into,
// which is settled after the callee is planned. A callee taking no such
// parameter has none of these.
using AmbientHandle = std::variant<
    OwnScopeReceiver, RunTimeClassArgument, CalledObject, SealedObject,
    HeldInterface>;

// Whether the value an origin names is the object the callee dispatches on. A
// scope, a called object, and a sealed endpoint each name one; the run-time
// class handed to a callee with no object is an ordinary first argument.
auto BindsAsReceiver(const AmbientHandle& handle) -> bool {
  return std::visit(
      Overloaded{
          [](const OwnScopeReceiver&) { return true; },
          [](const CalledObject&) { return true; },
          [](const SealedObject&) { return true; },
          [](const HeldInterface&) { return true; },
          [](const RunTimeClassArgument&) { return false; }},
      handle);
}

// The callee is named outright, and `handle`, where the callee takes one, names
// what its first parameter binds -- the object it dispatches on, or the
// run-time class its class runs as. A subroutine of a namespace unit (LRM
// 26.3) and a type-associated function of a class of no instance one declares
// (LRM 8.10) take neither.
struct NamedCallee {
  mir::Direct callee;
  std::optional<AmbientHandle> handle;
};

// The call of `behavior` on the object `object` points at, seen as the class
// introducing the behavior, a class or an interface class (LRM 8.20, 8.26.5).
auto DispatchingCallee(
    const UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId object,
    const mir::VirtualSlot& behavior) -> mir::Callee {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::ExprId receiver = BuildObjectDeref(
      unit, block, AsIntroducer(unit, block, object, behavior));
  return mir::Virtual{.receiver = receiver, .slot = behavior};
}

// The callee is a slot, and which implementation runs is the receiver's dynamic
// type to decide (LRM 8.20). The receiver rides the callee rather than the
// argument list, so nothing leads the arguments the source wrote.
struct DispatchedCallee {
  AmbientHandle receiver;
  mir::VirtualSlot slot;
};

// The callee is a static method (LRM 8.10) the specialization the calling code
// runs as settles (LRM 8.25), or what evaluates a default of one, so the call
// reads its code off the run-time class that code runs as and leads with
// nothing.
struct ResolvedMethodCallee {
  hir::ResolvedMethodId method;
};

using CalleeForm =
    std::variant<NamedCallee, DispatchedCallee, ResolvedMethodCallee>;

// The function evaluating a formal's default (LRM 13.5.3), a function of
// whatever declares the callee, made on the same handle the callee is, so a
// call omitting the formal asks the callee's own scope for its value; what it
// answers, and the type of that.
struct DefaultEvaluation {
  CalleeForm form;
  mir::TypeId type;
  Passing passing;
};

// The callee-interface facts a subroutine call needs, read uniformly however
// the callee is named: from its HIR declaration when this unit holds one, and
// from what another unit published about it when that unit does. `defaults`
// holds an evaluation at the position of each formal with a default.
struct SubroutineCallee {
  hir::SubroutineKind kind = hir::SubroutineKind::kFunction;
  std::optional<mir::TypeId> result_type;
  CompletionLayout completion;
  CalleeForm form;
  std::vector<std::optional<DefaultEvaluation>> defaults;
};

// A callee this unit can name: the target a direct call spells, and the slot it
// fills where it takes part in dispatch (LRM 8.20).
struct NamedTarget {
  mir::Direct direct;
  std::optional<mir::VirtualSlot> slot;
};

// A method of the same class evaluating a formal's default, and the type it
// answers.
struct MethodDefault {
  mir::Direct evaluator;
  mir::TypeId type;
  Passing passing;
};

// What a call reads off a class method it reaches: the interface it marshals
// against, what the call reaches the body by, and, at the position of each
// formal with a default, how it is evaluated.
struct MethodCalleeFacts {
  hir::SubroutineKind kind = hir::SubroutineKind::kFunction;
  std::vector<CalleeFormal> formals;
  NamedTarget target;
  std::vector<std::optional<MethodDefault>> defaults;
};

// Reads those facts off the declaration of the method the reference names,
// whichever unit defines its class.
auto ReadMethodCallee(
    UnitLowerer& unit_lowerer, const hir::ClassMethodTarget& callee)
    -> MethodCalleeFacts {
  const hir::ClassRegistry& classes = unit_lowerer.Hir().classes;
  const std::optional<mir::VirtualSlot> slot =
      classes.BehaviorOf(callee).transform(
          [&](const hir::ClassMethodTarget& behavior) {
            return unit_lowerer.VirtualSlotOf(behavior);
          });
  const hir::DeclaredMethods& methods =
      classes.Declaration(callee.owner).methods;
  const hir::DeclaredMethod& declared = methods.Get(callee.method);
  const hir::CalleeInterface& interface = declared.prototype.interface;
  std::vector<std::optional<MethodDefault>> defaults;
  for (const std::optional<hir::MethodId>& evaluator : declared.defaults) {
    defaults.push_back(evaluator.transform([&](hir::MethodId method) {
      const hir::DeclaredMethod& evaluating = methods.Get(method);
      return MethodDefault{
          .evaluator =
              mir::Direct{
                  .target = unit_lowerer.TranslateMethodTarget(
                      hir::ClassMethodTarget{
                          .owner = callee.owner, .method = method})},
          .type = unit_lowerer.TranslateType(evaluating.prototype.result_type),
          .passing = ResultPassingOf(evaluating.prototype.result_direction)};
    }));
  }
  return MethodCalleeFacts{
      .kind = interface.kind,
      .formals = CalleeFormalsOf(unit_lowerer, interface),
      .target =
          NamedTarget{
              .direct =
                  mir::Direct{
                      .target = unit_lowerer.TranslateMethodTarget(callee)},
              .slot = slot},
      .defaults = std::move(defaults)};
}

// The run-time class a call of `named` hands it, none where its class has none.
auto RunTimeClassHandedTo(const hir::StaticMethodCallRef& named)
    -> std::optional<AmbientHandle> {
  return named.run_time_class.transform(
      [](const hir::RunTimeClassReach& reach) {
        return AmbientHandle{RunTimeClassArgument{.reach = reach}};
      });
}

// How each default of the method `facts` is of is evaluated on `handle`, the
// one the call is made on: by a method of the class named outright, since the
// default is the one of the method the call names, whichever body the object's
// class runs for it.
auto DefaultsOnHandle(
    const MethodCalleeFacts& facts, const std::optional<AmbientHandle>& handle)
    -> std::vector<std::optional<DefaultEvaluation>> {
  std::vector<std::optional<DefaultEvaluation>> defaults;
  for (const std::optional<MethodDefault>& value : facts.defaults) {
    defaults.push_back(value.transform([&](const MethodDefault& method) {
      return DefaultEvaluation{
          .form = CalleeForm{NamedCallee{
              .callee = method.evaluator, .handle = handle}},
          .type = method.type,
          .passing = method.passing};
    }));
  }
  return defaults;
}

// How the static method `evaluator` evaluates a default.
auto EvaluationBy(
    UnitLowerer& unit_lowerer, const hir::StaticMethodCallRef& evaluator)
    -> DefaultEvaluation {
  const hir::SubroutinePrototype& evaluating =
      unit_lowerer.Hir()
          .classes.Declaration(evaluator.callee.owner)
          .methods.Get(evaluator.callee.method)
          .prototype;
  return DefaultEvaluation{
      .form =
          NamedCallee{
              .callee =
                  mir::Direct{
                      .target =
                          unit_lowerer.TranslateMethodTarget(evaluator.callee)},
              .handle = RunTimeClassHandedTo(evaluator)},
      .type = unit_lowerer.TranslateType(evaluating.result_type),
      .passing = ResultPassingOf(evaluating.result_direction)};
}

// The same of one the specialization the code at `frame` runs as settles.
auto EvaluationByResolved(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const hir::ResolvedMethodCallRef& evaluator) -> DefaultEvaluation {
  const hir::SubroutinePrototype& evaluating =
      frame.ResolvedMembers().methods.Get(evaluator.method).prototype;
  return DefaultEvaluation{
      .form = ResolvedMethodCallee{.method = evaluator.method},
      .type = unit_lowerer.TranslateType(evaluating.result_type),
      .passing = ResultPassingOf(evaluating.result_direction)};
}

// How each default the call `ref` omits is evaluated where the method is an
// interface class's (LRM 8.26.8).
auto InterfaceDefaults(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const hir::MethodCallRef& ref)
    -> std::vector<std::optional<DefaultEvaluation>> {
  std::vector<std::optional<DefaultEvaluation>> defaults;
  for (const std::optional<hir::StaticMethodRef>& evaluator :
       ref.interface_defaults) {
    defaults.push_back(
        evaluator.transform([&](const hir::StaticMethodRef& method) {
          return std::visit(
              Overloaded{
                  [&](const hir::StaticMethodCallRef& named) {
                    return EvaluationBy(unit_lowerer, named);
                  },
                  [&](const hir::ResolvedMethodCallRef& named) {
                    return EvaluationByResolved(unit_lowerer, frame, named);
                  }},
              method);
        }));
  }
  return defaults;
}

// What any call to a class method states about its boundary, whatever object
// it runs on: what the callee marshals against and yields, how it is named, and
// how each default the call may omit is evaluated.
auto PlanMethodBoundary(
    const MethodCalleeFacts& facts, std::optional<mir::TypeId> result_type,
    CalleeForm form, std::vector<std::optional<DefaultEvaluation>> defaults)
    -> SubroutineCallee {
  return SubroutineCallee{
      .kind = facts.kind,
      .result_type = result_type,
      .completion = BuildCompletionLayout(facts.formals, result_type),
      .form = std::move(form),
      .defaults = std::move(defaults)};
}

// Plans a call to an instance method (LRM 8.6), which leads with the object
// the source named, and nothing for a hook the library runs (LRM 18.6.2,
// 8.26.9). A call in mode `virtual` dispatches where the callee fills a slot;
// one in mode `super` runs the method it names (LRM 8.15).
auto PlanInstanceMethodCall(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const hir::MethodCallRef& ref, std::optional<mir::TypeId> result_type)
    -> std::optional<SubroutineCallee> {
  const std::optional<hir::ClassMethodTarget> runs =
      unit_lowerer.MethodRunBy(ref.callee);
  if (!runs.has_value()) {
    return std::nullopt;
  }
  MethodCalleeFacts facts = ReadMethodCallee(unit_lowerer, *runs);
  const AmbientHandle object{CalledObject{.receiver = ref.receiver}};
  std::vector<std::optional<DefaultEvaluation>> defaults =
      ref.interface_defaults.empty()
          ? DefaultsOnHandle(facts, object)
          : InterfaceDefaults(unit_lowerer, frame, ref);
  const auto named = [&] {
    return PlanMethodBoundary(
        facts, result_type,
        NamedCallee{.callee = facts.target.direct, .handle = object},
        std::move(defaults));
  };
  switch (ref.mode) {
    case hir::InvocationMode::kVirtual:
      if (std::optional<mir::VirtualSlot> slot = facts.target.slot) {
        return PlanMethodBoundary(
            facts, result_type,
            DispatchedCallee{.receiver = object, .slot = *std::move(slot)},
            std::move(defaults));
      }
      return named();
    case hir::InvocationMode::kSuper:
      return named();
  }
  throw InternalError("PlanInstanceMethodCall: unknown InvocationMode");
}

// Plans a call to a type-associated method (LRM 8.10), which has no object to
// dispatch on. One of a class with run-time classes leads with the one the call
// names: it reaches what that one keeps, and has no object to reach it through
// (LRM 6.22, 8.25).
auto PlanTypeAssociatedMethodCall(
    UnitLowerer& unit_lowerer, const hir::StaticMethodCallRef& ref,
    std::optional<mir::TypeId> result_type) -> SubroutineCallee {
  const MethodCalleeFacts facts = ReadMethodCallee(unit_lowerer, ref.callee);
  const std::optional<AmbientHandle> handle = RunTimeClassHandedTo(ref);
  return PlanMethodBoundary(
      facts, result_type,
      NamedCallee{.callee = facts.target.direct, .handle = handle},
      DefaultsOnHandle(facts, handle));
}

// Plans a call of a static method the specialization the code runs as settles
// (LRM 8.10, 8.25), off what the class of the code states of it.
auto PlanResolvedMethodCall(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const hir::ResolvedMethodCallRef& ref,
    std::optional<mir::TypeId> result_type) -> SubroutineCallee {
  const hir::ResolvedMethod& called =
      frame.ResolvedMembers().methods.Get(ref.method);
  const hir::CalleeInterface& interface = called.prototype.interface;
  SubroutineCallee plan;
  plan.kind = interface.kind;
  plan.result_type = result_type;
  plan.completion = BuildCompletionLayout(
      CalleeFormalsOf(unit_lowerer, interface), result_type);
  plan.form = ResolvedMethodCallee{.method = ref.method};
  for (const std::optional<hir::ResolvedMethodId>& evaluator :
       called.defaults) {
    plan.defaults.push_back(
        evaluator.transform([&](hir::ResolvedMethodId method) {
          return EvaluationByResolved(
              unit_lowerer, frame,
              hir::ResolvedMethodCallRef{.method = method});
        }));
  }
  return plan;
}

// How a call names a subroutine of its own scope, on that scope's object.
auto FormOfOwnSubroutine(
    const ExprLowerer& lowerer, const hir::StructuralSubroutineRef& ref)
    -> CalleeForm {
  return NamedCallee{
      .callee = lowerer.EnclosingScopeLowerer().TranslateStructuralSubroutine(
          ref.subroutine),
      .handle = AmbientHandle{OwnScopeReceiver{}}};
}

// How a call names a subroutine of a namespace, on no object.
auto FormOfNamespaceSubroutine(
    UnitLowerer& unit_lowerer, const hir::NamespaceSubroutineRef& ref)
    -> CalleeForm {
  return NamedCallee{
      .callee =
          mir::Direct{.target = unit_lowerer.MakeNamespaceCallableTarget(ref)},
      .handle = std::nullopt};
}

// The object a call of a subroutine another scope published is made on.
auto ReceiverOf(const hir::PublishedScopeMethodRef& ref) -> AmbientHandle {
  return std::visit(
      Overloaded{
          [](const hir::RoutedObjectRef& routed) {
            return AmbientHandle{SealedObject{.reference = routed}};
          },
          [](const hir::InterfaceInstanceAccessExpr& held) {
            return AmbientHandle{HeldInterface{.access = held}};
          }},
      ref.receiver);
}

// How a call names a subroutine another scope published, by its slot.
auto FormOfPublishedSubroutine(
    const UnitLowerer& unit_lowerer, const hir::PublishedScopeMethodRef& ref)
    -> CalleeForm {
  return DispatchedCallee{
      .receiver = ReceiverOf(ref),
      .slot =
          unit_lowerer.PublishedSubroutineSlot(ref.scope_class, ref.callable)};
}

// Reads the callee's interface out of whichever HIR reference names it, and
// nothing for a callee that is not a user subroutine -- a system, builtin,
// imported, or foreign one, each of which has its own boundary. Every user
// subroutine goes through this one reading, so a call site cannot state an
// interface the callee's definition does not have. The visit is exhaustive, so
// a callee kind added later is classified here rather than falling silently to
// one side.
auto PlanSubroutineCall(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::CallExpr& call,
    mir::TypeId call_result_type) -> std::optional<SubroutineCallee> {
  auto& unit_lowerer = lowerer.Owner();
  // The payload's result component is the call's own result type, unless the
  // callee is a task or void function, which yields none.
  const std::optional<mir::TypeId> result_type =
      call_result_type == unit_lowerer.Unit().builtins.void_type
          ? std::nullopt
          : std::optional<mir::TypeId>{call_result_type};
  using Planned = std::optional<SubroutineCallee>;
  return std::visit(
      Overloaded{
          [&](const hir::StructuralSubroutineRef& ref) -> Planned {
            const hir::SubroutineDecl& decl =
                lowerer.EnclosingScopeLowerer().LookupHirSubroutine(
                    ref.subroutine);
            SubroutineCallee plan;
            plan.kind = decl.kind;
            plan.result_type = result_type;
            plan.completion = BuildCompletionLayout(
                CalleeFormalsOf(unit_lowerer, decl), result_type);
            plan.form = FormOfOwnSubroutine(lowerer, ref);
            for (const hir::SubroutineParam& param : decl.params) {
              plan.defaults.push_back(param.default_evaluator.transform(
                  [&](hir::StructuralSubroutineId evaluator) {
                    const hir::SubroutineDecl& evaluating =
                        lowerer.EnclosingScopeLowerer().LookupHirSubroutine(
                            evaluator);
                    return DefaultEvaluation{
                        .form = FormOfOwnSubroutine(
                            lowerer,
                            hir::StructuralSubroutineRef{
                                .subroutine = evaluator}),
                        .type =
                            unit_lowerer.TranslateType(evaluating.result_type),
                        .passing =
                            ResultPassingOf(evaluating.result_direction)};
                  }));
            }
            return plan;
          },
          [&](const hir::NamespaceSubroutineRef& ref) -> Planned {
            const hir::NamespaceDeclaration& declared =
                unit_lowerer.Hir().namespaces.Declaration(ref.owner);
            const hir::NamespaceSubroutine& listed =
                declared.subroutines.Get(ref.subroutine);
            const hir::CalleeInterface& interface = listed.prototype.interface;
            SubroutineCallee plan;
            plan.kind = interface.kind;
            plan.result_type = result_type;
            plan.completion = BuildCompletionLayout(
                CalleeFormalsOf(unit_lowerer, interface), result_type);
            plan.form = FormOfNamespaceSubroutine(unit_lowerer, ref);
            for (const std::optional<hir::NamespaceSubroutineId>& evaluator :
                 listed.defaults) {
              plan.defaults.push_back(
                  evaluator.transform([&](hir::NamespaceSubroutineId callable) {
                    const hir::SubroutinePrototype& evaluating =
                        declared.subroutines.Get(callable).prototype;
                    return DefaultEvaluation{
                        .form = FormOfNamespaceSubroutine(
                            unit_lowerer,
                            hir::NamespaceSubroutineRef{
                                .owner = ref.owner, .subroutine = callable}),
                        .type =
                            unit_lowerer.TranslateType(evaluating.result_type),
                        .passing =
                            ResultPassingOf(evaluating.result_direction)};
                  }));
            }
            return plan;
          },
          [&](const hir::PublishedScopeMethodRef& ref) -> Planned {
            const hir::ScopeClassSignature& scope =
                unit_lowerer.Hir().scope_classes.Signature(ref.scope_class);
            const hir::ScopeCallable& listed =
                scope.callables.Get(ref.callable);
            const hir::SubroutinePrototype& published = listed.prototype;
            SubroutineCallee plan;
            plan.kind = published.interface.kind;
            plan.result_type = result_type;
            plan.completion = BuildCompletionLayout(
                CalleeFormalsOf(unit_lowerer, published.interface),
                result_type);
            plan.form = FormOfPublishedSubroutine(unit_lowerer, ref);
            for (const std::optional<hir::PublishedCallableId>& evaluator :
                 listed.defaults) {
              plan.defaults.push_back(
                  evaluator.transform([&](hir::PublishedCallableId callable) {
                    const hir::SubroutinePrototype& evaluating =
                        scope.callables.Get(callable).prototype;
                    return DefaultEvaluation{
                        .form = FormOfPublishedSubroutine(
                            unit_lowerer,
                            hir::PublishedScopeMethodRef{
                                .receiver = ref.receiver,
                                .scope_class = ref.scope_class,
                                .callable = callable,
                                .view_name = std::nullopt}),
                        .type =
                            unit_lowerer.TranslateType(evaluating.result_type),
                        .passing =
                            ResultPassingOf(evaluating.result_direction)};
                  }));
            }
            return plan;
          },
          [&](const hir::MethodCallRef& ref) -> Planned {
            return PlanInstanceMethodCall(
                unit_lowerer, frame, ref, result_type);
          },
          [&](const hir::StaticMethodCallRef& ref) -> Planned {
            return PlanTypeAssociatedMethodCall(unit_lowerer, ref, result_type);
          },
          [&](const hir::ResolvedMethodCallRef& ref) -> Planned {
            return PlanResolvedMethodCall(
                unit_lowerer, frame, ref, result_type);
          },
          [](const hir::SystemSubroutineRef&) -> Planned {
            return std::nullopt;
          },
          [](const hir::BuiltinMethodRef&) -> Planned { return std::nullopt; },
          [](const hir::EnumMethodRef&) -> Planned { return std::nullopt; },
          [](const hir::ArrayIteratorMethodRef&) -> Planned {
            return std::nullopt;
          },
          [](const hir::PastValueRef&) -> Planned { return std::nullopt; },
          [](const hir::ValueChangeRef&) -> Planned { return std::nullopt; },
          [](const hir::ForeignImportRef&) -> Planned { return std::nullopt; }},
      call.callee);
}

// The call itself, still unowned, alongside the actual places the components it
// writes back land in.
struct EmittedCall {
  mir::Expr call;
  std::vector<CompletionWriteback> writebacks;
};

// The borrowed pointer an instance method's body reads as its `self`. `this`
// is the running body's own self binding, which is already such a pointer;
// any other handle is evaluated and the managed wrapper opened to reach the
// object.
auto BuildReceiverPointer(
    ExprLowerer& lowerer, const WalkFrame& frame, hir::ExprId receiver)
    -> diag::Result<mir::ExprId> {
  mir::Builder block = frame.Builder();
  const hir::Expr& expr = lowerer.HirExprs().Get(receiver);
  if (IsThisHandle(expr)) {
    return block.Add(MakeSelfRefExpr(frame));
  }
  auto handle = lowerer.LowerExpr(expr, frame);
  if (!handle) return std::unexpected(std::move(handle.error()));
  return BuildObjectPointer(
      lowerer.Owner().Unit(), block, block.Add(*std::move(handle)));
}

// Evaluates the ambient handle a callee's first parameter binds, in the block
// the call is being emitted into.
auto BuildAmbientHandle(
    ExprLowerer& lowerer, const WalkFrame& frame, const AmbientHandle& handle)
    -> diag::Result<mir::ExprId> {
  return std::visit(
      Overloaded{
          [&](const OwnScopeReceiver&) -> diag::Result<mir::ExprId> {
            return BuildEnclosingScopeReceiver(
                frame, lowerer.Owner().Unit(), mir::EnclosingHops{.value = 0});
          },
          [&](const RunTimeClassArgument& a) -> diag::Result<mir::ExprId> {
            return BuildReachedRunTimeClass(lowerer, frame, a.reach);
          },
          [&](const CalledObject& o) -> diag::Result<mir::ExprId> {
            return BuildReceiverPointer(lowerer, frame, o.receiver);
          },
          [&](const SealedObject& s) -> diag::Result<mir::ExprId> {
            return lowerer.EnclosingScopeLowerer().RouteEnd(
                frame, s.reference.id);
          },
          [&](const HeldInterface& h) -> diag::Result<mir::ExprId> {
            return HeldInterfaceObject(lowerer, frame, h.access);
          }},
      handle);
}

// Where the first parameter of the callee `form` names comes from, or nothing
// for a callee taking none.
auto AmbientHandleOf(const CalleeForm& form) -> std::optional<AmbientHandle> {
  using Handle = std::optional<AmbientHandle>;
  return std::visit(
      Overloaded{
          [](const NamedCallee& named) { return named.handle; },
          [](const DispatchedCallee& dispatched) {
            return Handle{dispatched.receiver};
          },
          [](const ResolvedMethodCallee&) { return Handle{}; }},
      form);
}

// The class handle the call `form` names is made through, where that handle
// is not `this` (LRM 8.4).
auto ClassHandleOf(
    const base::Arena<hir::Expr, hir::ExprId>& exprs, const CalleeForm& form)
    -> std::optional<hir::ExprId> {
  const std::optional<AmbientHandle> handle = AmbientHandleOf(form);
  const auto* called =
      handle.has_value() ? std::get_if<CalledObject>(&*handle) : nullptr;
  if (called == nullptr || IsThisHandle(exprs.Get(called->receiver))) {
    return std::nullopt;
  }
  return called->receiver;
}

// The class handle a call holds the object it is made on through, where it
// holds one: the one the source named the object by, where the call leaves a
// formal to a default, `omits_any`, whose evaluation the object has to outlive.
auto HeldHandleOf(
    const base::Arena<hir::Expr, hir::ExprId>& exprs, const CalleeForm& form,
    bool omits_any) -> std::optional<hir::ExprId> {
  if (!omits_any) return std::nullopt;
  return ClassHandleOf(exprs, form);
}

// A component landing in an actual is what gives a call something to sequence
// once it completes.
auto WritesBack(const SubroutineCallee& plan) -> bool {
  return std::ranges::any_of(
      plan.completion.formals, [](const CompletionLayout::Formal& formal) {
        return formal.component.has_value();
      });
}

// Whether the call `call` of the callee `plan` takes steps of its own around
// the call it makes, which then lives in a scope of its own: it writes values
// back once the callee completes, or it holds the object it is made on while
// the defaults it leaves are evaluated and the callee runs. With neither, the
// call stands on its own.
auto TakesSteps(
    const base::Arena<hir::Expr, hir::ExprId>& exprs, const hir::CallExpr& call,
    const SubroutineCallee& plan) -> bool {
  return WritesBack(plan) ||
         HeldHandleOf(exprs, plan.form, OmitsAny(exprs, RequiredOperands(call)))
             .has_value();
}

// The value the handle of `form` names, evaluated in the block `frame` is
// writing, or nothing for a callee taking none.
auto EvaluateHandle(
    ExprLowerer& lowerer, const WalkFrame& frame, const CalleeForm& form)
    -> diag::Result<std::optional<mir::ExprId>> {
  const std::optional<AmbientHandle> handle = AmbientHandleOf(form);
  if (!handle.has_value()) return std::nullopt;
  auto value = BuildAmbientHandle(lowerer, frame, *handle);
  if (!value) return std::unexpected(std::move(value.error()));
  return std::optional{*value};
}

// What the evaluator `form` names is made on where the call's own handle
// evaluated to `called`: that value where it is an object, and otherwise the
// run-time class the evaluator is handed, if any, which costs nothing to name
// again and need not be what the call is made on (LRM 8.26.8).
auto HandleOfDefault(
    ExprLowerer& lowerer, const WalkFrame& frame, const CalleeForm& form,
    std::optional<mir::ExprId> called)
    -> diag::Result<std::optional<mir::ExprId>> {
  if (AmbientHandleOf(form).transform(BindsAsReceiver).value_or(false)) {
    return called;
  }
  return EvaluateHandle(lowerer, frame, form);
}

// The code of the method `method` that the specialization the body runs as
// settles (LRM 8.25), as a callee: read off the run-time class the body runs
// as, where it stands with its prototype erased, and converted back to
// `prototype`, which it has.
auto ResolvedCodeAs(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    hir::ResolvedMethodId method, const mir::CallableCode& prototype)
    -> mir::Callee {
  mir::Builder block = frame.Builder();
  const mir::ExprId erased = block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kRunTimeClassResolvedMethod,
          std::nullopt,
          {BuildOwnRunTimeClass(frame, unit),
           mir::BuildMachineCount(unit, block, method.value)},
          mir::ErasedFunction(unit.types)));
  return mir::Indirect{
      .code = block.Add(
          mir::Expr{
              .data = mir::CastExpr{.operand = erased},
              .type = mir::FunctionTypeOf(unit.types, prototype)})};
}

// What the method `called` takes ahead of its formals, as the type it takes it
// at: an object as the root every object is.
auto LeadTypeOf(
    const mir::CompilationUnit& unit, const hir::ResolvedMethod& called)
    -> std::optional<mir::TypeId> {
  switch (called.lead) {
    case hir::ResolvedMethodLead::kObject:
      return mir::ObjectRootPointer(unit.types);
    case hir::ResolvedMethodLead::kRunTimeClass:
      return mir::RunTimeClassPointer(unit.types);
    case hir::ResolvedMethodLead::kNone:
      return std::nullopt;
  }
  throw InternalError("LeadTypeOf: unknown ResolvedMethodLead");
}

// The same for a method that is no constructor, by what the class of the body
// states of it.
auto CodeOfResolvedMethod(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    hir::ResolvedMethodId method) -> mir::Callee {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::ResolvedMethod& called =
      frame.ResolvedMembers().methods.Get(method);
  return ResolvedCodeAs(
      unit, frame, method,
      PrototypeOf(unit_lowerer, called.prototype, LeadTypeOf(unit, called)));
}

// What a call of the static method `method`, which the specialization the body
// runs as settles, leads with: the run-time class the method runs for, where
// the code states that it is entered with one.
auto LeadOfResolvedMethod(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    hir::ResolvedMethodId method) -> std::optional<mir::ExprId> {
  switch (frame.ResolvedMembers().methods.Get(method).lead) {
    case hir::ResolvedMethodLead::kRunTimeClass:
      return BuildRunTimeClassOfResolvedMethod(
          unit_lowerer.Unit(), frame, method);
    case hir::ResolvedMethodLead::kNone:
      return std::nullopt;
    case hir::ResolvedMethodLead::kObject:
      break;
  }
  throw InternalError(
      "LeadOfResolvedMethod: a method run on an object is called on none -- "
      "please report this as a bug");
}

// How a call names the callee `form` names and what leads the arguments the
// source wrote, where its handle evaluated to `handle`.
auto ResolveCalleeOn(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, const CalleeForm& form,
    std::optional<mir::ExprId> handle) -> ResolvedCallee {
  mir::Builder block = frame.Builder();
  return std::visit(
      Overloaded{
          [&](const NamedCallee& named) -> ResolvedCallee {
            if (!named.handle.has_value()) {
              return ResolvedCallee{
                  .callee = named.callee, .leading = std::nullopt};
            }
            if (!BindsAsReceiver(*named.handle)) {
              return ResolvedCallee{.callee = named.callee, .leading = handle};
            }
            return ResolvedCallee{
                .callee =
                    mir::Direct{
                        .target = named.callee.target,
                        .receiver = BuildObjectDeref(
                            unit_lowerer.Unit(), block, *handle)},
                .leading = std::nullopt};
          },
          [&](const DispatchedCallee& dispatched) -> ResolvedCallee {
            return ResolvedCallee{
                .callee = DispatchingCallee(
                    unit_lowerer, block, *handle, dispatched.slot),
                .leading = std::nullopt};
          },
          [&](const ResolvedMethodCallee& called) -> ResolvedCallee {
            return ResolvedCallee{
                .callee =
                    CodeOfResolvedMethod(unit_lowerer, frame, called.method),
                .leading =
                    LeadOfResolvedMethod(unit_lowerer, frame, called.method)};
          }},
      form);
}

// What the handle of `form` names, evaluated once for a call that leaves a
// formal to a default: a default is evaluated on the object the callee is made
// on, so the one value stands at both. Where the call holds its object through
// `held`, the class handle the source named it by, the call keeps a share of
// the handle for as long as it runs, in the scope of its own `frame` writes,
// and opens it once on it: a default may let go of every other handle to the
// object, or point the one the source named at another, and the call is still
// made on the object it began with (LRM 8.4, 13.5.3).
auto EvaluateSharedHandle(
    ExprLowerer& lowerer, const WalkFrame& frame, const CalleeForm& form,
    std::optional<hir::ExprId> held)
    -> diag::Result<std::optional<mir::ExprId>> {
  if (held.has_value()) {
    auto value = lowerer.LowerExpr(lowerer.HirExprs().Get(*held), frame);
    if (!value) return std::unexpected(std::move(value.error()));
    mir::Builder block = frame.Builder();
    const mir::ExprId held = block.Add(*std::move(value));
    const mir::TypeId type = block.Get(held).type;
    const mir::LocalId share = DeclareLocal(frame, held);
    return std::optional{EvaluatedOnce(
        frame,
        BuildObjectPointer(
            lowerer.Owner().Unit(), block, block.ReadLocal(share, type)))};
  }
  auto handle = EvaluateHandle(lowerer, frame, form);
  if (!handle) return std::unexpected(std::move(handle.error()));
  return handle->transform(
      [&](mir::ExprId value) { return EvaluatedOnce(frame, value); });
}

// What a function evaluating a default answers, of the function `form` names
// with `handle`, called with `earlier`, what the call binds each formal before
// it, and handing on the report `frame` hands on, so what the default reads is
// stated where the callee's own reads are.
auto CallDefaultEvaluator(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, const CalleeForm& form,
    std::optional<mir::ExprId> handle, std::span<const mir::ExprId> earlier,
    mir::TypeId answered) -> mir::ExprId {
  ResolvedCallee evaluator = ResolveCalleeOn(unit_lowerer, frame, form, handle);
  std::vector<mir::ExprId> arguments;
  arguments.reserve(earlier.size() + 1);
  if (evaluator.leading.has_value()) arguments.push_back(*evaluator.leading);
  arguments.insert(arguments.end(), earlier.begin(), earlier.end());
  return BuildFunctionCall(
      unit_lowerer.Unit(), frame, std::move(evaluator.callee),
      std::move(arguments), answered);
}

auto EvaluateOmitted(
    ExprLowerer& lowerer, const WalkFrame& frame, const SubroutineCallee& plan,
    std::size_t position, std::optional<mir::ExprId> called,
    std::span<const mir::ExprId> earlier) -> diag::Result<EvaluatedDefault> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  if (position >= plan.defaults.size() ||
      !plan.defaults[position].has_value()) {
    throw InternalError(
        "EvaluateOmitted: an omitted formal has a default its callee "
        "evaluates");
  }
  const DefaultEvaluation& evaluation = *plan.defaults[position];
  auto handle = HandleOfDefault(lowerer, frame, evaluation.form, called);
  if (!handle) return std::unexpected(std::move(handle.error()));
  return EvaluatedDefault{
      .answer = CallDefaultEvaluator(
          unit_lowerer, frame, evaluation.form, *handle, earlier,
          PassedTypeOf(
              unit_lowerer.Unit(), evaluation.type, evaluation.passing)),
      .type = evaluation.type};
}

// Whether an actual of type `actual` is handed to a formal of type `formal`
// as a value of any type: a formal of `dynamic_type` takes a value of whichever
// type its actual has, and keeps that type with it (LRM 15.4.9). An actual
// already of that type is handed on as it is.
auto TakenAsAny(
    const UnitLowerer& unit_lowerer, mir::TypeId formal, hir::TypeId actual)
    -> bool {
  return unit_lowerer.Unit().types.Get(formal).IsDeclaredBy(
             support::LibraryDecl::kAny) &&
         !unit_lowerer.Hir().types.Get(actual).Is<hir::DynamicType>();
}

// The identity a value of `type` is kept with, as the machine text a call
// names it by.
auto IdentityText(
    UnitLowerer& unit_lowerer, mir::Builder block, hir::TypeId type)
    -> mir::ExprId {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  return block.Add(
      mir::MakeStringLiteral(unit, EquivalenceIdentityOf(unit_lowerer, type)));
}

// `value`, of `type`, as a value of the type `any` holding a copy of it.
auto MadeAny(
    UnitLowerer& unit_lowerer, mir::Builder block, hir::TypeId type,
    mir::ExprId value, mir::TypeId any) -> mir::ExprId {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = support::BuiltinFn::kAnyMake},
          {ConvertToType(unit, block, value, unit_lowerer.TranslateType(type)),
           IdentityText(unit_lowerer, block, type)},
          any));
}

// The variable `place` names, of `type`, as a reference of the type
// `reference` to a value of any type (LRM 13.5.2, 15.4.9), as Rust makes a
// `&mut dyn Any` of a `&mut T`. A value received through it is written into a
// local of the frame, and a closure the frame lends then assigns that local to
// the variable, so it lands as any assignment to the variable does. The frame
// outlasts the call the reference is handed to, so both live as long as it.
auto SeenAsAny(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, hir::TypeId type,
    const AccessPath& place, mir::TypeId reference) -> mir::ExprId {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const mir::TypeId seen = unit_lowerer.TranslateType(type);
  const mir::TypeId seen_reference =
      *ParamTypeOf(unit, seen, hir::ParamDirection::kRef);
  const AccessPath incoming{
      .owner = MaterializedTemporary(
          frame, block.Add(BuildDefaultValueExpr(unit, block, seen))),
      .descent = {}};
  const auto incoming_reference = [&] {
    return AtType(
        unit, block, PathReference(unit, block, incoming), seen_reference);
  };

  ClosureBuilder carry(unit, frame, support::ClosureKind::kFn);
  mir::Builder body = carry.Body();
  const AccessPath received{
      .owner = SnapshotPlaceIntoClosure(
          unit_lowerer, frame, carry, incoming_reference()),
      .descent = {}};
  // The call the variable is bound for runs past the statement building the
  // closure, so what keeps the variable's storage is held by the frame.
  const mir::ExprId bound = AtType(
      unit, block,
      PathBoundReference(
          unit, block, place,
          [&](mir::ExprId leased) {
            return MaterializedTemporary(frame, leased);
          }),
      seen_reference);
  const AccessPath variable{
      .owner = SnapshotPlaceIntoClosure(unit_lowerer, frame, carry, bound),
      .descent = {}};
  body.AppendStmt(
      mir::ExprStmt{
          .expr = body.Add(BuildStoreExpr(
              unit, body, variable, PathValue(unit, body, received)))});
  const mir::ExprId lent = BuildBorrowedClosure(
      unit, block, MaterializedTemporary(frame, block.Add(carry.BuildVoid())));

  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{
              .target = support::BuiltinFn::kSeeAsAny,
              .type_arguments = {seen}},
          {incoming_reference(), IdentityText(unit_lowerer, block, type), lent},
          reference));
}

}  // namespace

auto PlaceAnswered(
    const WalkFrame& frame, mir::ExprId reference, mir::TypeId type,
    const hir::Expr& omitted) -> Lvalue {
  return Lvalue{
      .form =
          AccessPath{
              .owner = MaterializedTemporary(frame, reference), .descent = {}},
      .type = type,
      .source_type = omitted.type,
      .span = omitted.span};
}

namespace {

auto ReferenceToHeld(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::LocalId held,
    mir::TypeId type) -> mir::ExprId {
  mir::Builder block = frame.Builder();
  return EvaluatedOnce(
      frame,
      AtType(
          unit, block,
          BuildReferenceArg(
              unit, block, block.Add(mir::MakeLocalRefExpr(held, type)), type),
          *ParamTypeOf(unit, type, hir::ParamDirection::kRef)));
}

}  // namespace

auto OmitsAny(
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    std::span<const hir::ExprId> operands) -> bool {
  return std::ranges::any_of(operands, [&](hir::ExprId id) {
    return std::holds_alternative<hir::CalleeDefaultExpr>(exprs.Get(id).data);
  });
}

auto HeldActuals::HoldValue(
    const WalkFrame& frame, std::size_t position, mir::ExprId value)
    -> mir::ExprId {
  if (!omits_any_) return value;
  mir::Builder block = frame.Builder();
  const mir::TypeId type = block.Get(value).type;
  const mir::LocalId held = DeclareLocal(frame, value);
  earlier_[position] =
      ReferenceToHeld(unit_lowerer_->Unit(), frame, held, type);
  return block.ReadLocal(held, type);
}

auto HeldActuals::HoldReference(
    const WalkFrame& frame, std::size_t position, mir::ExprId reference)
    -> mir::ExprId {
  if (!omits_any_) return reference;
  earlier_[position] = EvaluatedOnce(frame, reference);
  return earlier_[position];
}

void HeldActuals::HoldStartValue(
    const WalkFrame& frame, std::size_t position, hir::TypeId formal) {
  if (!omits_any_) return;
  mir::Builder block = frame.Builder();
  earlier_[position] = ReferenceToHeld(
      unit_lowerer_->Unit(), frame,
      DeclareLocal(
          frame,
          block.Add(BuildDefaultValueFromHir(*unit_lowerer_, block, formal))),
      unit_lowerer_->TranslateType(formal));
}

namespace {

// The function the scope declaring the import `ref` names evaluates the default
// of its formal at `position` with (LRM 13.5.3, 35.5.4).
auto ImportDefaultEvaluation(
    ExprLowerer& lowerer, const hir::ForeignImportRef& ref,
    std::size_t position) -> DefaultEvaluation {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  if (!ref.declaring_scope.has_value()) {
    throw InternalError(
        "ImportDefaultEvaluation: a call leaving a formal to its default names "
        "the scope evaluating it");
  }
  const auto named = [&](const auto& defaults) -> const auto& {
    if (position >= defaults.size() || !defaults[position].has_value()) {
      throw InternalError(
          "ImportDefaultEvaluation: a formal left to its default has one its "
          "scope evaluates");
    }
    return *defaults[position];
  };
  return std::visit(
      Overloaded{
          [&](const hir::OwnDeclaringScope& own) {
            const hir::StructuralSubroutineId evaluator = named(own.defaults);
            const hir::SubroutineDecl& declared =
                lowerer.EnclosingScopeLowerer().LookupHirSubroutine(evaluator);
            return DefaultEvaluation{
                .form = FormOfOwnSubroutine(
                    lowerer,
                    hir::StructuralSubroutineRef{.subroutine = evaluator}),
                .type = unit_lowerer.TranslateType(declared.result_type),
                .passing = ResultPassingOf(declared.result_direction)};
          },
          [&](const hir::PublishedDeclaringScope& published) {
            const hir::PublishedCallableId evaluator =
                named(published.defaults);
            const hir::SubroutinePrototype& prototype =
                unit_lowerer.Hir()
                    .scope_classes.Signature(published.scope_class)
                    .callables.Get(evaluator)
                    .prototype;
            return DefaultEvaluation{
                .form = FormOfPublishedSubroutine(
                    unit_lowerer,
                    hir::PublishedScopeMethodRef{
                        .receiver = published.receiver,
                        .scope_class = published.scope_class,
                        .callable = evaluator,
                        .view_name = std::nullopt}),
                .type = unit_lowerer.TranslateType(prototype.result_type),
                .passing = ResultPassingOf(prototype.result_direction)};
          },
          [&](const hir::NamespaceDeclaringScope& space) {
            const hir::NamespaceSubroutineId evaluator = named(space.defaults);
            const hir::SubroutinePrototype& prototype =
                unit_lowerer.Hir()
                    .namespaces.SubroutineOf(space.owner, evaluator)
                    .prototype;
            return DefaultEvaluation{
                .form = FormOfNamespaceSubroutine(
                    unit_lowerer,
                    hir::NamespaceSubroutineRef{
                        .owner = space.owner, .subroutine = evaluator}),
                .type = unit_lowerer.TranslateType(prototype.result_type),
                .passing = ResultPassingOf(prototype.result_direction)};
          }},
      *ref.declaring_scope);
}

}  // namespace

auto EvaluateImportDefault(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::ForeignImportRef& ref, std::size_t position,
    const HeldActuals& held) -> diag::Result<EvaluatedDefault> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  const hir::ForeignImportDecl& import =
      unit_lowerer.Hir().foreign_imports.Get(ref.id);
  std::vector<mir::ExprId> earlier;
  const std::span<const mir::ExprId> before = held.Before(position);
  for (std::size_t j = 0; j < before.size(); ++j) {
    if (support::CrossesAtFormalType(import.params[j].passing)) {
      earlier.push_back(before[j]);
    }
  }
  const DefaultEvaluation evaluation =
      ImportDefaultEvaluation(lowerer, ref, position);
  auto handle = EvaluateHandle(lowerer, frame, evaluation.form);
  if (!handle) return std::unexpected(std::move(handle.error()));
  return EvaluatedDefault{
      .answer = CallDefaultEvaluator(
          unit_lowerer, frame, evaluation.form, *handle, earlier,
          PassedTypeOf(
              unit_lowerer.Unit(), evaluation.type, evaluation.passing)),
      .type = evaluation.type};
}

namespace {

// A copy of the value of `expr`, in the block `frame` is writing, as a place.
auto CopiedValue(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::Expr& expr)
    -> diag::Result<AccessPath> {
  auto value = lowerer.LowerExpr(expr, frame);
  if (!value) return std::unexpected(std::move(value.error()));
  return AccessPath{
      .owner =
          MaterializedTemporary(frame, frame.Builder().Add(*std::move(value))),
      .descent = {}};
}

}  // namespace

auto EmitBoundActual(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::Expr& actual,
    Passing passing, hir::TypeId formal) -> diag::Result<mir::ExprId> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::TypeId type = lowerer.Owner().TranslateType(formal);
  switch (passing) {
    case Passing::kByReference:
    case Passing::kByReadOnlyReference: {
      // What a callee may only read is the value an argument has, and where the
      // walk reads sampled or past values that is no longer what the storage
      // holds, so the call lends a copy of that value (LRM 16.5.1).
      const bool lends_a_copy = passing == Passing::kByReadOnlyReference &&
                                (frame.reads_as_of == ReadsAsOf::kPreponed ||
                                 !frame.prior_ticks.empty());
      auto named = lends_a_copy ? CopiedValue(lowerer, frame, actual)
                                : lowerer.LowerLhsExpr(actual, frame);
      if (!named) return std::unexpected(std::move(named.error()));
      const mir::TypeId reference = PassedTypeOf(unit, type, passing);
      return TakenAsAny(lowerer.Owner(), type, actual.type)
                 ? SeenAsAny(
                       lowerer.Owner(), frame, actual.type, *named, reference)
                 : AtType(
                       unit, block,
                       PathBoundReference(
                           unit, block, *named,
                           [](mir::ExprId leased) { return leased; }),
                       reference);
    }
    case Passing::kByValue: {
      auto lowered = lowerer.LowerExpr(actual, frame);
      if (!lowered) return std::unexpected(std::move(lowered.error()));
      const mir::ExprId value = block.Add(*std::move(lowered));
      // LRM 13.5.1, 10.8: an input passes its value into the formal as an
      // assignment to it would.
      return TakenAsAny(lowerer.Owner(), type, actual.type)
                 ? MadeAny(lowerer.Owner(), block, actual.type, value, type)
                 : BuildDeclaredValue(
                       lowerer.Owner(), block, formal,
                       AtType(unit, block, value, type));
    }
  }
  throw InternalError("EmitBoundActual: unknown passing");
}

namespace {

// What a call binds its formals to: the arguments handed the callee, in order,
// and where each value it completes with is written back.
struct BoundFormals {
  std::vector<mir::ExprId> arguments;
  std::vector<CompletionWriteback> writebacks;
};

// Binds each formal to what the call wrote or to what `answered` evaluates of
// its default, in the order a call evaluates them.
auto BindFormals(
    ExprLowerer& lowerer, const WalkFrame& frame,
    std::span<const CompletionLayout::Formal> formals,
    std::span<const hir::ExprId> operands,
    const std::function<diag::Result<EvaluatedDefault>(
        std::size_t, std::span<const mir::ExprId>)>& answered)
    -> diag::Result<BoundFormals> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const auto& hir_exprs = lowerer.HirExprs();
  mir::Builder block = frame.Builder();
  HeldActuals held(
      lowerer.Owner(), operands.size(), OmitsAny(hir_exprs, operands));
  std::vector<std::optional<mir::ExprId>> arguments(operands.size());
  std::vector<std::optional<CompletionWriteback>> writebacks(operands.size());

  const auto bind = [&](std::size_t i) -> diag::Result<void> {
    const CompletionLayout::Formal& formal = formals[i];
    const hir::Expr& hir_arg = hir_exprs.Get(operands[i]);
    const bool omitted =
        std::holds_alternative<hir::CalleeDefaultExpr>(hir_arg.data);
    // What a call writes back to: the actual it wrote, or the place the default
    // of a formal it omitted names (LRM 13.5.3).
    const auto written_place = [&] -> diag::Result<Lvalue> {
      if (!omitted) return LowerLvalue(lowerer, hir_arg, frame);
      auto place = answered(i, held.Before(i));
      if (!place) return std::unexpected(std::move(place.error()));
      return PlaceAnswered(frame, place->answer, place->type, hir_arg);
    };

    // Exhaustive over the directions, so one added to the language is bound
    // here rather than silently passed as a value.
    switch (formal.direction) {
      // An `output` passes no argument, and binds the actual's place for the
      // writeback once the call completes.
      case hir::ParamDirection::kOutput: {
        auto place_or = written_place();
        if (!place_or) return std::unexpected(std::move(place_or.error()));
        writebacks[i] = CompletionWriteback{
            .target = *std::move(place_or),
            .component = *formal.component,
            .type = formal.type};
        held.HoldStartValue(frame, i, formal.source_type);
        return {};
      }

      // An `inout` passes its incoming value, brought to the formal's type as
      // an assignment to the formal would bring it, and is written back the
      // same way; the source writes the actual once (LRM 13.5).
      case hir::ParamDirection::kInOut: {
        auto place_or = written_place();
        if (!place_or) return std::unexpected(std::move(place_or.error()));
        auto actual =
            ReadThenWrite(lowerer.Owner(), frame, *std::move(place_or));
        if (!actual) return std::unexpected(std::move(actual.error()));
        arguments[i] = held.HoldValue(
            frame, i,
            BuildDeclaredValue(
                lowerer.Owner(), block, formal.source_type,
                ConvertToType(unit, block, actual->incoming, formal.type)));
        writebacks[i] = CompletionWriteback{
            .target = std::move(actual->lvalue),
            .component = *formal.component,
            .type = formal.type};
        return {};
      }

      case hir::ParamDirection::kRef:
      case hir::ParamDirection::kConstRef: {
        if (omitted) {
          auto reference = answered(i, held.Before(i));
          if (!reference) return std::unexpected(std::move(reference.error()));
          arguments[i] = held.HoldReference(
              frame, i,
              AtType(
                  unit, block, reference->answer,
                  *ParamTypeOf(unit, formal.type, formal.direction)));
          return {};
        }
        auto bound = EmitBoundActual(
            lowerer, frame, hir_arg, *ParamPassingOf(formal.direction),
            formal.source_type);
        if (!bound) return std::unexpected(std::move(bound.error()));
        arguments[i] = held.HoldReference(frame, i, *bound);
        return {};
      }

      // An omitted input is the value the callee's default evaluates to, which
      // the function evaluating it answers as the formal's declared type holds
      // it.
      case hir::ParamDirection::kInput: {
        if (omitted) {
          auto value = answered(i, held.Before(i));
          if (!value) return std::unexpected(std::move(value.error()));
          arguments[i] = held.HoldValue(
              frame, i, AtType(unit, block, value->answer, formal.type));
          return {};
        }
        auto bound = EmitBoundActual(
            lowerer, frame, hir_arg, Passing::kByValue, formal.source_type);
        if (!bound) return std::unexpected(std::move(bound.error()));
        arguments[i] = held.HoldValue(frame, i, *bound);
        return {};
      }
    }
    throw InternalError("BindFormals: unknown parameter direction");
  };
  if (auto visited = ForEachInCallOrder(hir_exprs, operands, bind); !visited) {
    return std::unexpected(std::move(visited.error()));
  }

  BoundFormals bound;
  for (const std::optional<mir::ExprId>& argument : arguments) {
    if (argument.has_value()) bound.arguments.push_back(*argument);
  }
  for (std::optional<CompletionWriteback>& writeback : writebacks) {
    if (writeback.has_value()) {
      bound.writebacks.push_back(*std::move(writeback));
    }
  }
  return bound;
}

// Emits the call boundary into `frame`: the callee with whatever leads the
// arguments the source wrote, and each actual bound by its direction -- an
// `input` value, an `inout`'s incoming value, an `output`'s nothing, a `ref`
// cell alias. The call is typed with the protocol its callee states, so whether
// the caller awaits it is readable from the call alone.
auto EmitSubroutineCall(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::CallExpr& call,
    const SubroutineCallee& plan) -> diag::Result<EmittedCall> {
  if (call.arguments.size() != plan.completion.formals.size()) {
    throw InternalError("EmitSubroutineCall: argument / formal count mismatch");
  }
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const auto& hir_exprs = lowerer.HirExprs();

  const mir::TypeId call_result_type = SubroutineCallType(
      unit, plan.kind, CompletionPayloadType(unit, plan.completion.components));

  // The object the call is made on is formed after the arguments the source
  // wrote, as in any call, unless a default needs it first: then it is formed
  // as the first default is reached, once, and every default and the callee
  // are made on it, as a construction creates its object there (LRM 13.5).
  const std::vector<hir::ExprId> operands = RequiredOperands(call);
  const std::optional<hir::ExprId> held =
      HeldHandleOf(hir_exprs, plan.form, OmitsAny(hir_exprs, operands));
  std::optional<std::optional<mir::ExprId>> handle;
  auto bound = BindFormals(
      lowerer, frame, plan.completion.formals, operands,
      [&](std::size_t position, std::span<const mir::ExprId> earlier)
          -> diag::Result<EvaluatedDefault> {
        if (!handle.has_value()) {
          auto shared = EvaluateSharedHandle(lowerer, frame, plan.form, held);
          if (!shared) return std::unexpected(std::move(shared.error()));
          handle = *shared;
        }
        return EvaluateOmitted(
            lowerer, frame, plan, position, *handle, earlier);
      });
  if (!bound) return std::unexpected(std::move(bound.error()));
  if (!handle.has_value()) {
    auto evaluated = EvaluateHandle(lowerer, frame, plan.form);
    if (!evaluated) return std::unexpected(std::move(evaluated.error()));
    handle = *evaluated;
  }
  ResolvedCallee resolved =
      ResolveCalleeOn(lowerer.Owner(), frame, plan.form, *handle);

  std::vector<mir::ExprId> call_args;
  call_args.reserve(call.arguments.size() + 1);
  if (resolved.leading.has_value()) {
    call_args.push_back(*resolved.leading);
  }
  call_args.insert(
      call_args.end(), bound->arguments.begin(), bound->arguments.end());

  // A call made where an evaluation states what it reaches hands that report
  // on, so the function states what it reads as it runs (LRM 9.4.2); any other
  // call hands none.
  if (ReportParamTypeOf(unit, plan.kind).has_value()) {
    call_args.push_back(BuildReportHandedOn(unit, frame));
  }

  return EmittedCall{
      .call = mir::MakeCallExpr(
          std::move(resolved.callee), std::move(call_args), call_result_type),
      .writebacks = std::move(bound->writebacks)};
}

// Emits the call, binds its completion, and writes each output component back
// to its actual, into whichever body `frame` is currently writing, which is
// the scope of the call's own: what the call holds ends with it.
auto EmitCallSteps(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::CallExpr& call,
    const SubroutineCallee& plan) -> diag::Result<BoundCompletion> {
  auto emitted = EmitSubroutineCall(lowerer, frame, call, plan);
  if (!emitted) return std::unexpected(std::move(emitted.error()));

  return BindCompletion(
      lowerer, frame, std::move(emitted->call), emitted->writebacks);
}

auto LowerCallInItsOwnScope(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::CallExpr& call,
    const SubroutineCallee& plan) -> diag::Result<mir::Expr> {
  // A call that settles no value, a task's or a void function's, is a statement
  // (LRM 13.5), whose own steps await it and write back, so none reaches an
  // expression with steps to take.
  if (!plan.result_type.has_value()) {
    throw InternalError(
        "LowerCallInItsOwnScope: a call with steps of its own that settles no "
        "value is a statement, never an operand -- please report this as a "
        "bug");
  }

  // The completion is bound and written back here and now, so the steps are one
  // block expression, which yields the function's result, and the call stays
  // where it was written.
  BlockBuilder steps(frame);
  auto bound = EmitCallSteps(lowerer, steps.Frame(), call, plan);
  if (!bound) return std::unexpected(std::move(bound.error()));
  return steps.Build(ProjectCompletionComponent(
      steps.Body(), bound->Local(), bound->payload_type, kCompletionResult,
      *plan.result_type));
}

}  // namespace

auto BuildMethodCall(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const hir::ClassMethodTarget& callee, std::optional<mir::ExprId> receiver,
    std::span<const mir::ExprId> arguments, hir::TypeId result_type)
    -> mir::ExprId {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const MethodCalleeFacts facts = ReadMethodCallee(unit_lowerer, callee);
  if (facts.kind != hir::SubroutineKind::kFunction) {
    throw InternalError(
        "BuildMethodCall: a call no source expression stands for is of a "
        "function");
  }
  if (arguments.size() != facts.formals.size()) {
    throw InternalError("BuildMethodCall: argument / formal count mismatch");
  }
  // A method of an object dispatches where it fills a slot and is called by
  // name otherwise; a type-associated one is called by name on nothing.
  mir::Callee named = facts.target.direct;
  if (receiver.has_value()) {
    const mir::ExprId object =
        BuildObjectPointer(unit, block, block.AsValue(unit.types, *receiver));
    if (facts.target.slot.has_value()) {
      named =
          DispatchingCallee(unit_lowerer, block, object, *facts.target.slot);
    } else {
      named = mir::Direct{
          .target = facts.target.direct.target,
          .receiver = BuildObjectDeref(unit, block, object)};
    }
  }
  std::vector<mir::ExprId> bound;
  bound.reserve(arguments.size());
  for (std::size_t i = 0; i < arguments.size(); ++i) {
    const CalleeFormal& formal = facts.formals[i];
    switch (formal.direction) {
      case hir::ParamDirection::kInput:
        bound.push_back(BuildDeclaredValue(
            unit_lowerer, block, formal.source_type,
            ConvertToType(
                unit, block, block.AsValue(unit.types, arguments[i]),
                formal.type)));
        break;
      case hir::ParamDirection::kRef:
      case hir::ParamDirection::kConstRef:
        bound.push_back(AtType(
            unit, block, arguments[i],
            *ParamTypeOf(unit, formal.type, formal.direction)));
        break;
      case hir::ParamDirection::kOutput:
      case hir::ParamDirection::kInOut:
        throw InternalError(
            "BuildMethodCall: a formal written back once the call completes");
    }
  }
  const mir::TypeId result = unit_lowerer.TranslateType(result_type);
  return BuildFunctionCall(
      unit, frame, std::move(named), std::move(bound),
      result == unit.builtins.void_type ? std::nullopt
                                        : std::optional<mir::TypeId>{result});
}

auto LowerSubroutineCallStmtForm(
    ProcessLowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    mir::TypeId result_type) -> std::optional<diag::Result<mir::Stmt>> {
  const std::optional<SubroutineCallee> planned =
      PlanSubroutineCall(lowerer, frame, call, result_type);
  if (!planned.has_value()) return std::nullopt;
  const SubroutineCallee& callee = *planned;

  // Only a call that takes steps of its own and settles no value: a task, whose
  // completion is awaited here and written back after it, as a C++ body writes
  // `auto r = co_await t(); n = r.next;`, or a void function. A valued function
  // hands its caller the component it read, so it is an expression the caller
  // consumes.
  const bool steps_only = TakesSteps(lowerer.HirExprs(), call, callee) &&
                          !callee.result_type.has_value();
  if (!steps_only) return std::nullopt;

  BlockBuilder steps(frame);
  auto bound = EmitCallSteps(lowerer, steps.Frame(), call, callee);
  if (!bound) {
    return diag::Result<mir::Stmt>{std::unexpected(std::move(bound.error()))};
  }
  return diag::Result<mir::Stmt>{steps.BuildStatement()};
}

namespace {

// What `call` evaluates that its arguments name again: what reaches the
// instance its callee is called on, where an argument reads a member out of
// that same instance. In no particular order, each once.
auto SourcesNamedAgain(
    const base::Arena<hir::Expr, hir::ExprId>& exprs, const hir::CallExpr& call)
    -> std::vector<hir::ExprId> {
  std::vector<hir::ExprId> sources;
  const auto collect = [&](hir::ExprId id, hir::OperandSlot) {
    const auto* primary = std::get_if<hir::PrimaryExpr>(&exprs.Get(id).data);
    const auto* opaque = primary == nullptr
                             ? nullptr
                             : std::get_if<hir::OpaqueValueRef>(&primary->data);
    if (opaque != nullptr && !std::ranges::contains(sources, opaque->source)) {
      sources.push_back(opaque->source);
    }
  };
  for (const std::optional<hir::ExprId>& argument : call.arguments) {
    if (!argument.has_value()) continue;
    if (const auto* member = std::get_if<hir::InterfaceMemberAccessExpr>(
            &exprs.Get(*argument).data)) {
      hir::ReachInstanceAccess(member->instance, collect);
    }
  }
  return sources;
}

// Whether `call` is the value of a name a view computes from the triggered
// state of an event (LRM 15.5.3).
auto ComputesFromTriggeredState(
    const UnitLowerer& unit_lowerer, const hir::CallExpr& call) -> bool {
  const auto* callee = std::get_if<hir::PublishedScopeMethodRef>(&call.callee);
  return callee != nullptr && callee->view_name.has_value() &&
         unit_lowerer.Hir()
             .scope_classes.Signature(callee->scope_class)
             .ViewComputed(*callee->view_name)
             .reads_triggered_state;
}

}  // namespace

auto LowerSubroutineCall(
    ExprLowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    mir::TypeId result_type) -> std::optional<diag::Result<mir::Expr>> {
  // The past value of the state is a record of the event's own, and the event
  // the call is handed answers only as it stands now (LRM 16.5.1).
  if (!frame.prior_ticks.empty() &&
      ComputesFromTriggeredState(lowerer.Owner(), call)) {
    return diag::Result<mir::Expr>{diag::Fail(
        frame.span, diag::DiagCode::kUnsupportedExpressionForm,
        "a past value of a modport 'input' whose expression reads 'triggered' "
        "is not yet supported")};
  }

  if (const std::vector<hir::ExprId> sources =
          SourcesNamedAgain(lowerer.HirExprs(), call);
      std::ranges::any_of(
          sources, [&](hir::ExprId source) { return !frame.Binds(source); })) {
    BlockBuilder steps(frame);
    auto saved = SaveValues(lowerer, sources, steps.Frame());
    if (!saved) {
      return diag::Result<mir::Expr>{std::unexpected(std::move(saved.error()))};
    }
    auto made = LowerSubroutineCall(
        lowerer, steps.Frame().WithBoundExprs(*saved), call, result_type);
    if (!made.has_value() || !*made) return made;
    return diag::Result<mir::Expr>{
        steps.Build(steps.Body().Add(**std::move(made)))};
  }

  const std::optional<SubroutineCallee> planned =
      PlanSubroutineCall(lowerer, frame, call, result_type);
  if (!planned.has_value()) return std::nullopt;
  const SubroutineCallee& callee = *planned;

  if (TakesSteps(lowerer.HirExprs(), call, callee)) {
    return LowerCallInItsOwnScope(lowerer, frame, call, callee);
  }

  // With nothing to sequence, the call is the expression, and its result is
  // read straight out of the completion it yields. A void callee's completion
  // carries no component to read, so the call stands as the expression itself.
  auto emitted = EmitSubroutineCall(lowerer, frame, call, callee);
  if (!emitted) {
    return diag::Result<mir::Expr>{std::unexpected(std::move(emitted.error()))};
  }
  if (!callee.result_type.has_value()) {
    return diag::Result<mir::Expr>{std::move(emitted->call)};
  }
  mir::Builder block = frame.Builder();
  const mir::ExprId completion = block.Add(std::move(emitted->call));
  return diag::Result<mir::Expr>{mir::MakeFieldAccessExpr(
      completion, mir::ComponentFieldTarget{.position = kCompletionResult},
      *callee.result_type)};
}

namespace {

// The bodies a call of a function enters: the function, and the function
// evaluating each default the call leaves to it, which is made on the handle
// the function is (LRM 13.5.3).
auto FunctionBodiesEntered(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::Expr& hir_call,
    const hir::CallExpr& call) -> diag::Result<std::vector<ResolvedCallee>> {
  const std::optional<SubroutineCallee> planned = PlanSubroutineCall(
      lowerer, frame, call, lowerer.Owner().TranslateType(hir_call.type));
  if (!planned.has_value() || planned->kind != hir::SubroutineKind::kFunction) {
    throw InternalError(
        "FunctionBodiesEntered: a call an implicit list follows names "
        "something other than a function");
  }
  auto handle = EvaluateHandle(lowerer, frame, planned->form);
  if (!handle) return std::unexpected(std::move(handle.error()));
  std::vector<ResolvedCallee> entered{
      ResolveCalleeOn(lowerer.Owner(), frame, planned->form, *handle)};
  const std::vector<hir::ExprId> operands = RequiredOperands(call);
  for (std::size_t i = 0; i < operands.size(); ++i) {
    if (!std::holds_alternative<hir::CalleeDefaultExpr>(
            lowerer.HirExprs().Get(operands[i]).data)) {
      continue;
    }
    if (i >= planned->defaults.size() || !planned->defaults[i].has_value()) {
      throw InternalError(
          "FunctionBodiesEntered: an omitted formal has a default its callee "
          "evaluates");
    }
    const CalleeForm& evaluator = planned->defaults[i]->form;
    auto made_on = HandleOfDefault(lowerer, frame, evaluator, *handle);
    if (!made_on) return std::unexpected(std::move(made_on.error()));
    entered.push_back(
        ResolveCalleeOn(lowerer.Owner(), frame, evaluator, *made_on));
  }
  return entered;
}

// The bodies a call of a DPI-C import enters: none of its foreign body, which
// reads nothing a list can hold, and the function the declaring scope evaluates
// each default the call leaves with (LRM 35.5.4, 13.5.3).
auto ImportBodiesEntered(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::CallExpr& call,
    const hir::ForeignImportRef& ref)
    -> diag::Result<std::vector<ResolvedCallee>> {
  std::vector<ResolvedCallee> entered;
  const std::vector<hir::ExprId> operands = RequiredOperands(call);
  for (std::size_t i = 0; i < operands.size(); ++i) {
    if (!std::holds_alternative<hir::CalleeDefaultExpr>(
            lowerer.HirExprs().Get(operands[i]).data)) {
      continue;
    }
    const DefaultEvaluation evaluation =
        ImportDefaultEvaluation(lowerer, ref, i);
    auto handle = EvaluateHandle(lowerer, frame, evaluation.form);
    if (!handle) return std::unexpected(std::move(handle.error()));
    entered.push_back(
        ResolveCalleeOn(lowerer.Owner(), frame, evaluation.form, *handle));
  }
  return entered;
}

}  // namespace

auto ResolveBodiesEntered(
    ExprLowerer& lowerer, const WalkFrame& frame, hir::ExprId call_id)
    -> diag::Result<std::vector<ResolvedCallee>> {
  // What the base a static method is called through reads is the list's own,
  // from the text; the call is what the list follows.
  const hir::Expr& hir_call =
      hir::IgnoreStaticMemberBase(lowerer.HirExprs(), call_id);
  const auto* call = std::get_if<hir::CallExpr>(&hir_call.data);
  if (call == nullptr) {
    throw InternalError(
        "ResolveBodiesEntered: a call an implicit list follows names an "
        "expression that is not a call");
  }
  const auto function = [&] {
    return FunctionBodiesEntered(lowerer, frame, hir_call, *call);
  };
  const auto none = [] -> diag::Result<std::vector<ResolvedCallee>> {
    throw InternalError(
        "ResolveBodiesEntered: a call an implicit list follows names "
        "something other than a function");
  };
  return std::visit(
      Overloaded{
          [&](const hir::StructuralSubroutineRef&) { return function(); },
          [&](const hir::NamespaceSubroutineRef&) { return function(); },
          [&](const hir::PublishedScopeMethodRef&) { return function(); },
          [&](const hir::MethodCallRef&) { return function(); },
          [&](const hir::StaticMethodCallRef&) { return function(); },
          [&](const hir::ResolvedMethodCallRef&) { return function(); },
          [&](const hir::ForeignImportRef& ref) {
            return ImportBodiesEntered(lowerer, frame, *call, ref);
          },
          [&](const hir::SystemSubroutineRef&) { return none(); },
          [&](const hir::BuiltinMethodRef&) { return none(); },
          [&](const hir::EnumMethodRef&) { return none(); },
          [&](const hir::ArrayIteratorMethodRef&) { return none(); },
          [&](const hir::PastValueRef&) { return none(); },
          [&](const hir::ValueChangeRef&) { return none(); }},
      call->callee);
}

auto ConstructorOf(UnitLowerer& unit_lowerer, hir::ClassId cls)
    -> EnteredConstructor {
  const hir::ClassRegistry& classes = unit_lowerer.Hir().classes;
  EnteredConstructor constructor{
      .formals = ConstructorFormalsOf(unit_lowerer, cls), .defaults = {}};
  for (const std::optional<hir::ClassMethodTarget>& method :
       classes.Declaration(cls).constructor->defaults) {
    constructor.defaults.push_back(
        method.transform([&](const hir::ClassMethodTarget& evaluator) {
          return EnteredConstructor::Default{
              .prototype = &classes.Declaration(evaluator.owner)
                                .methods.Get(evaluator.method)
                                .prototype,
              .evaluator = evaluator};
        }));
  }
  return constructor;
}

auto ResolvedConstructorOf(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    hir::ResolvedMethodId constructor) -> EnteredConstructor {
  const hir::ResolvedMethod& called =
      frame.ResolvedMembers().methods.Get(constructor);
  EnteredConstructor entered{
      .formals = CalleeFormalsOf(unit_lowerer, called.prototype.interface),
      .defaults = {}};
  for (const std::optional<hir::ResolvedMethodId>& method : called.defaults) {
    entered.defaults.push_back(
        method.transform([&](hir::ResolvedMethodId evaluator) {
          return EnteredConstructor::Default{
              .prototype =
                  &frame.ResolvedMembers().methods.Get(evaluator).prototype,
              .evaluator = evaluator};
        }));
  }
  return entered;
}

auto CodeOfResolvedConstructor(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    hir::ResolvedMethodId constructor) -> mir::Callee {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  return ResolvedCodeAs(
      unit, frame, constructor,
      ConstructorPrototype(
          unit_lowerer,
          frame.ResolvedMembers().methods.Get(constructor).prototype.interface,
          mir::ObjectRootPointer(unit.types)));
}

namespace {

// How a construction names what evaluates the default `evaluated` of a formal
// it leaves out, run on the object `object` points at.
auto ConstructorDefaultOn(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const EnteredConstructor::Default& evaluated, mir::ExprId object)
    -> ResolvedCallee {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  return std::visit(
      Overloaded{
          [&](const hir::ClassMethodTarget& method) {
            return ResolvedCallee{
                .callee =
                    mir::Direct{
                        .target = unit_lowerer.TranslateMethodTarget(method),
                        .receiver = BuildObjectDeref(unit, block, object)},
                .leading = std::nullopt};
          },
          [&](hir::ResolvedMethodId method) {
            return ResolvedCallee{
                .callee = CodeOfResolvedMethod(unit_lowerer, frame, method),
                .leading = ObjectAs(
                    block, object, mir::ObjectRootPointer(unit.types))};
          }},
      evaluated.evaluator);
}

}  // namespace

auto EmitConstructionActuals(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const EnteredConstructor& constructor, std::span<const hir::ExprId> actuals,
    const std::function<mir::ExprId()>& object)
    -> diag::Result<std::vector<mir::ExprId>> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const CompletionLayout layout =
      BuildCompletionLayout(constructor.formals, std::nullopt);
  if (actuals.size() != layout.formals.size()) {
    throw InternalError(
        "EmitConstructionActuals: argument / formal count mismatch");
  }
  // A default is evaluated by a method of the class that wrote it, which for a
  // formal a `default` keyword took is a class this one extends (LRM 8.17), on
  // the object being built. It takes the formals before the one it evaluates in
  // the constructor that wrote it, and those are the ones just before that
  // formal in any constructor that took it, since a `default` takes them in
  // their order.
  auto bound = BindFormals(
      lowerer, frame, layout.formals, actuals,
      [&](std::size_t position, std::span<const mir::ExprId> earlier)
          -> diag::Result<EvaluatedDefault> {
        const std::optional<EnteredConstructor::Default>& evaluated =
            constructor.defaults[position];
        if (!evaluated.has_value()) {
          throw InternalError(
              "EmitConstructionActuals: a constructor's formal a construction "
              "omits has a default the class evaluates");
        }
        const hir::SubroutinePrototype& evaluating = *evaluated->prototype;
        const std::span<const mir::ExprId> taken =
            earlier.last(evaluating.interface.params.size());
        ResolvedCallee evaluator =
            ConstructorDefaultOn(unit_lowerer, frame, *evaluated, object());
        std::vector<mir::ExprId> arguments;
        if (evaluator.leading.has_value()) {
          arguments.push_back(*evaluator.leading);
        }
        arguments.insert(arguments.end(), taken.begin(), taken.end());
        const mir::TypeId type =
            unit_lowerer.TranslateType(evaluating.result_type);
        return EvaluatedDefault{
            .answer = BuildFunctionCall(
                unit, frame, std::move(evaluator.callee), std::move(arguments),
                PassedTypeOf(
                    unit, type, ResultPassingOf(evaluating.result_direction))),
            .type = type};
      });
  if (!bound) return std::unexpected(std::move(bound.error()));
  return std::move(bound->arguments);
}

}  // namespace lyra::lowering::hir_to_mir

#pragma once

#include <algorithm>
#include <cstdint>
#include <functional>
#include <optional>
#include <span>
#include <utility>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/fixed_name.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/resolved_members.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::mir {
struct Class;
struct Block;
}  // namespace lyra::mir

namespace lyra::lowering::hir_to_mir {

class BreakTarget;
class CallableBindings;
class SampledPlaces;
class SampledProperties;
struct SettledPath;
struct WalkFrame;

// What a scope the walk is inside owes on its normal ways out -- falling off
// its end, or a `return`, `break` or `continue` jumping out of it -- and the
// next such scope around it. Each way out emits `emit` where it leaves, as
// clang's code generation keeps a normal cleanup on its scope stack and emits
// it on every normal edge out of the scope. A departure leaves without it. A
// scope pushes one only where it owes something, and what it owes is its own
// business: whoever leaves through it runs it without knowing what it is.
struct NormalCleanup {
  std::function<void(const WalkFrame& at)> emit;
  const NormalCleanup* outer = nullptr;
};

// How the code being lowered reaches the activation it runs in, by which a
// `disable` finds it (LRM 9.6.2), and the variable saying which named scope
// that stands inside. A static process has both in the instance it belongs to,
// which runs it once at a time; anything called or started has both in locals
// of its own, since any number of its activations stand at once.
struct ActivationOfInstance {};

struct ActivationOfCall {
  mir::LocalId position;
  mir::LocalId call;
};

using OwnActivation = std::variant<ActivationOfInstance, ActivationOfCall>;

// A named scope the code being lowered stands inside, in the activation it runs
// in: what a jump past it leaves, and the next such scope around it. The
// scope's lowering owns it on its stack.
struct NamedScopeAround {
  hir::ProceduralScopeId scope;
  BreakTarget* leaves = nullptr;
  const NamedScopeAround* outer = nullptr;
};

// The arguments of a call made later than its statement is reached, in a body
// of its own: a deferred assertion's action, whose by-value arguments are
// evaluated where the assertion is (LRM 16.4). Each of `operands` the call
// reads as a value is lowered in `statement` and carried into the body, as a
// C++ lambda's init-capture is; one it designates -- a `ref` actual -- is
// designated in the body, when the call runs.
struct ArgumentsEvaluatedEarlier {
  std::span<const hir::ExprId> operands;
  const WalkFrame* statement = nullptr;
};

// An evaluation whose every call is an ordinary call.
struct PotentiallyEvaluated {};

// An evaluation that states the places it reaches in `report` -- an object a
// property is read on, an interface variable read through a handle, a function
// called -- where a waiting process decides its wait by it (LRM 9.4.2), or an
// implicit list is collected (LRM 9.2.2.2.1). Each place is stated where the
// evaluation reaches it, from the value it reached it through, so the
// evaluation is the one the source wrote.
struct ReportingEvaluation {
  mir::LocalId report;
};

// A position the standard evaluates while the design is elaborated, which this
// compiler evaluates as each object is built -- a value a parameter or a local
// parameter is settled to, a generate construct's condition, label or loop
// step, how many ticks `$past` reaches back: each call there is a constant
// function call, and hands a report of its own, so each starts afresh.
struct ConstantEvaluated {};

// The form a function runs for a constant function call: each call it makes is
// one too, and hands on `report`, the local holding the report it was handed.
struct ImmediateFunctionContext {
  mir::LocalId report;
};

// What evaluation the code being lowered is made for, which decides the report
// each call it makes hands on: an ordinary one, an evaluation that states what
// it reaches (LRM 9.4.2), or one about a constant function call (LRM 13.4.3).
// The ordinary one and the two about a constant function call take the names
// clang's Sema gives those expression evaluation contexts.
using EvaluationContext = std::variant<
    PotentiallyEvaluated, ReportingEvaluation, ConstantEvaluated,
    ImmediateFunctionContext>;

// An expression the source wrote, bound to the binding holding the value it
// stands for while a subtree is lowered, so every use of it there names that
// value and none evaluates it, as clang's code generation binds an opaque
// value to what it was evaluated to.
struct BoundExpr {
  hir::ExprId expr;
  BindingOriginId origin;
};

// A class the walk is in or can climb to, and the identity it was minted
// under. Reaching one is reaching the other: a reference to a member reads its
// type off the declaration and qualifies its target with the owner, so a walk
// that resolved only one of the two would immediately go looking for the
// other. `enclosing` is the member the class a generate block published keeps
// the scope that built it in, which is how a walk climbs out of it, and
// `published` is the pointer to that published class a walk climbing to this
// one answers with: what a body reaches of a scope enclosing it is what that
// scope published, whichever body it is. So a scope the walk only climbs to is
// known by its published class alone, and holds no declaration in `cls`.
struct EnclosingClass {
  mir::Class* cls = nullptr;
  mir::ClassId id{};
  std::optional<mir::ClassFieldTarget> enclosing;
  std::optional<mir::TypeId> published;
};

// How a body reaches the instance of the structural scope its outward
// references count from. A body of a namespace unit belongs to no instance,
// since nothing replicates a namespace (LRM 26.2), and neither does a body of a
// class one declares. A body of a structural scope is that instance. A body of
// a class the scope declares belongs to one instance of it (LRM 6.22): the
// first its run-time class is applied to, which the body reaches through that
// run-time class, however it holds it. A body of a covergroup the scope
// declares belongs to one (LRM 19.3) and reaches it through what it was handed:
// the member the object records it in, or -- where no object records it, in a
// type-associated body or in the body recording it -- the parameter its
// callers supply, which is a binding of the body like any other so a closure
// inside it reaches the instance by capture. Whoever declares the body says
// which, because only it knows where the body was written; these are one
// closed set because they answer one question, and every consumer that needs
// the instance asks it once.
struct NoScope {};

struct ScopeIsSelf {};

struct ScopeThroughRunTimeClass {};

struct ScopeThroughMember {
  mir::FieldId member;
};

struct ScopeThroughParameter {};

using StructuralBase = std::variant<
    NoScope, ScopeIsSelf, ScopeThroughRunTimeClass, ScopeThroughMember,
    ScopeThroughParameter>;

// How a body of a class with run-time classes (LRM 6.22, 8.25) holds the one it
// runs as: through the member the object records the one it was made of in --
// declared by the first class of its lineage that has any, so an object records
// one whatever its class extends -- read at the super depth of the body's
// class, its position among the classes of that lineage that have any, as a JVM
// reads a class's primary super display; or as the parameter a body no object
// records it for is handed, a binding like any other so a closure inside the
// body reaches it by capture.
struct RunTimeClassThroughMember {
  mir::ClassFieldTarget member;
  std::uint32_t super_depth = 0;
};

struct RunTimeClassThroughParameter {};

using OwnRunTimeClass =
    std::variant<RunTimeClassThroughMember, RunTimeClassThroughParameter>;

// Singly-linked node carrying a class's parent chain so a leaf reference
// can read the declared type of a member at `hops > 0`. Each node lives on
// the stack frame of the construction walk that pushed it; the chain extends
// one node per class opened during traversal.
struct ScopeChainNode {
  EnclosingClass outer;
  const ScopeChainNode* parent = nullptr;
};

// Which of a variable's two values a read of it answers with. The sampled value
// of an expression is defined over the sampled values of the variables it reads
// (LRM 16.5.1), so lowering an operand under `kPreponed` is that definition
// applied at the one site a leaf read is built.
enum class ReadsAsOf : std::uint8_t {
  kNow,
  kPreponed,
};

// Per-recursion traversal context for HIR-to-MIR. Carried by value through
// every dispatcher method and per-kind handler. Walk-invariant facts (the
// compilation unit being constructed, builtins) live on the Lowerer class,
// not here. WalkFrame holds only state that genuinely changes from one
// recursion to the next.
//
// A handler writes nested IR through the frame's current targets; output that
// belongs to the compilation unit as a whole -- a synthesized type, a
// deferred-check site -- is appended to the unit directly, since it has no
// place on a per-recursion frame.
struct WalkFrame {
  // The class write target: the class a class-constructing task builds,
  // entered via `WithClass`, with its identity, so an owner-qualified field or
  // method target names it without a reverse lookup. Its class is null
  // outside class handlers.
  EnclosingClass current_class;

  // The classes around the current one, innermost first. Populated by
  // `WithClass` when the construction
  // walk opens a new class. Read via `EnclosingClassAtHops` to resolve a member
  // reference at `hops > 0`. This is the object-graph axis, distinct from the
  // lexical binding axis carried by `bindings`.
  const ScopeChainNode* outer_classes = nullptr;

  // The block whatever is being lowered goes into, its nodes and any step it
  // takes. It runs exactly when the code lowered into it runs, so a construct
  // that evaluates an operand only on some runs lowers that operand into a
  // block of its own (LRM 11.3.5). Set when a walker opens a
  // new block (process body, nested block body, fork branch body, closure body,
  // a block expression) and entered via `WithBlock`. Null outside a block. A
  // block places statements and exprs; it does not resolve a reference to its
  // binding.
  mir::Block* current_block = nullptr;

  // The piece of source being lowered: every node built into the current
  // block takes it, as the one it was lowered from. Set where the walk starts
  // on a construct the source wrote, and none where it starts on none.
  source::SpanId span;

  // Which value a read of an observable cell answers with while this subtree is
  // lowered. Set for the operand of a construct that reads sampled values (LRM
  // 16.5.1); the frame is carried by value, so it reaches that operand and
  // nothing beside it.
  ReadsAsOf reads_as_of = ReadsAsOf::kNow;

  // Whether the body being lowered runs as a function call, as a function, a
  // constructor and a final procedure do (LRM 9.2.3). Such a body cannot wait
  // (LRM 13.4), and what it schedules past its return is allowed only where the
  // calling thread was created by an initial or always procedure, or a fork of
  // one (LRM 13.4.4). Set where a callable's frame is built; a fork branch is a
  // process of its own.
  bool runs_as_function_call = false;

  // Whether the code being lowered may run before the design activates, as the
  // initializer of a static variable does (LRM 10.5) and so what one calls may.
  // Which of its calls do is known only at run time.
  bool may_run_before_activation = false;

  // What evaluation the code being lowered is made for. A callable boundary
  // leaves it behind, since the report it hands on is a variable of this body.
  EvaluationContext evaluation_context = PotentiallyEvaluated{};

  // The binding-resolution context of the callable body being lowered: a
  // reference resolves to a binding through it, and entering a closure body
  // installs a child context whose parent is this one (so a capture forwards
  // one callable boundary at a time). Stable through nested blocks of one
  // callable; replaced at a callable boundary.
  CallableBindings* bindings = nullptr;

  // The name of the scope the construct being lowered is written in, which
  // it reports as its own (LRM 21.2.1.5). Set where a declaration scope builds
  // the frame its bodies descend from, and again wherever a procedural scope
  // is entered; it points at an answer that outlives the lowering.
  const hir::FixedName* scope_name = nullptr;

  // What the scope whose bodies are being lowered arms so its code's sampled
  // reads answer (LRM 16.5.1): each read that answers with the Preponed value
  // states here the storage it reads. Set where a declaration scope builds the
  // frame its bodies descend from, and owned by that scope's lowering.
  SampledPlaces* sampled_places = nullptr;

  // The properties of its objects whose sampled values the class whose bodies
  // are being lowered reads (LRM 16.5.1): each read of one that answers with
  // the Preponed value states it here. Set where a class builds the frame its
  // bodies descend from, and owned by that class's lowering; none outside a
  // class's bodies, where no property is named without an object.
  SampledProperties* sampled_properties = nullptr;

  // The queue the innermost enclosing select is taken from, while that select's
  // index or bounds are lowered: what `$` there reads the last index of (LRM
  // 7.10.1). The select evaluates the queue once and owns this on its stack
  // frame; it is set per select, so each `$` of a nested `q[r[$]]` reads the
  // queue its own select is taken from. Null outside such a subtree.
  const SettledPath* selected_queue = nullptr;

  // The loop a `break` lowered here leaves: the innermost loop the source
  // wrote around it (LRM 12.8), the outermost of the nest a `foreach` is built
  // as, or a walk over an array's entries that a visit may end early. The
  // break names it rather than leaving the innermost loop, because what the
  // break stands in -- a case's items, built as a switch or a block left by a
  // break of its own -- is not that loop. The loop lowering owns it on its
  // stack, and it is null outside any loop of this body.
  BreakTarget* break_leaves = nullptr;

  // The block a `continue` lowered here leaves, where the innermost loop has
  // statements of its own to run once the source's body of it ends (LRM 12.8).
  // Null where a `continue` is the loop's own, and outside any loop of this
  // body.
  BreakTarget* continue_leaves = nullptr;

  // The innermost loop's preheader: the block holding that loop, where what
  // each pass would otherwise build again is built once, ahead of the loop.
  // Null outside any loop of this body.
  mir::Block* loop_preheader = nullptr;

  // Whether this is a statement the source wrote, where a stop no loop repeats
  // is reached once. Code the lowering writes for itself is a body that is its
  // own loop, which reuses a wait from the top of that body.
  bool in_source_statements = false;

  // What the scopes of this body the walk is inside owe on their normal ways
  // out, innermost first, each owned on the stack of its scope's lowering.
  // `loop_normal_cleanups` is what of that stood outside the body of the loop
  // a `break` leaves, so a `break` or `continue` runs what is in front of it.
  const NormalCleanup* normal_cleanups = nullptr;
  const NormalCleanup* loop_normal_cleanups = nullptr;

  // The activation this code runs in, absent in code that keeps none, and the
  // named scopes it stands inside there, the innermost first.
  std::optional<OwnActivation> activation;
  const NamedScopeAround* named_scopes = nullptr;

  // How this body reaches the instance of the structural scope its outward
  // references count from. Settled once where the body's frame is built, so
  // nothing that resolves a reference asks what kind of body it is in.
  StructuralBase structural_base;

  // How this body holds the run-time class it runs as, where it is a body of a
  // class that has any; settled where its frame is built, as the structural
  // base is. Absent in any other body.
  std::optional<OwnRunTimeClass> own_run_time_class;

  // What the class whose body this is states of each member its code names that
  // its run-time class resolves (LRM 8.25). Null in a body of no class.
  const hir::ResolvedMembers* resolved_members = nullptr;

  // The call being lowered into a body that runs after its statement, whose
  // by-value arguments that statement evaluates. Null elsewhere.
  const ArgumentsEvaluatedEarlier* arguments_evaluated_earlier = nullptr;

  // The expressions bound to a value while this subtree is lowered, each use
  // of one naming the value it is bound to. Empty where none is.
  std::span<const BoundExpr> bound_exprs;

  // The sampled value functions whose operand the walk is in, outermost first,
  // each reading as of an earlier tick of its clock (LRM 16.9.3): a piece the
  // outermost one's history kept, read through the rest, answers with what
  // that history holds. Empty wherever the walk reads as of the current step.
  std::span<const hir::ExprId> prior_ticks;

  // Whether what the walk is in is evaluated as its default sampled value (LRM
  // 16.5.1): a triggered state there is false, and a call is made anew over its
  // arguments' defaults, since no tick has answered it.
  bool default_sampled_value = false;

  // The local holding the problem of the call of `randomize()` a constraint is
  // stated to (LRM 18.5, 18.7), in a constraint block's body or the
  // constraints written with a call. Absent anywhere no constraint is lowered.
  std::optional<mir::LocalId> constraint_problem;

  // The local holding the object a call of `randomize()` randomizes, which the
  // call's constraints and listed variables reach its members through (LRM
  // 18.7, 18.11). Absent outside that call.
  std::optional<mir::LocalId> randomized_object;

  // How far out of `self` that instance sits, in class-chain steps. Answered
  // per alternative rather than by testing for one, so a body that reaches its
  // instance some further way has to say how far out it sits.
  [[nodiscard]] auto StructuralBaseHops() const -> std::uint32_t {
    return std::visit(
        Overloaded{
            [](const NoScope&) -> std::uint32_t { return 0; },
            [](const ScopeIsSelf&) -> std::uint32_t { return 0; },
            [](const ScopeThroughRunTimeClass&) -> std::uint32_t { return 1; },
            [](const ScopeThroughMember&) -> std::uint32_t { return 1; },
            [](const ScopeThroughParameter&) -> std::uint32_t { return 1; }},
        structural_base);
  }

  // Pushes `cls` as the current class and links the previous one into the
  // outer chain through `chain_node`, which the caller stack-allocates so its
  // lifetime spans the descent.
  [[nodiscard]] auto WithClass(
      const EnclosingClass& cls, ScopeChainNode& chain_node) const
      -> WalkFrame {
    chain_node.outer = current_class;
    chain_node.parent = outer_classes;
    WalkFrame next = *this;
    next.current_class = cls;
    next.outer_classes =
        current_class.cls != nullptr ? &chain_node : outer_classes;
    return next;
  }

  // Starts the walk of a structural scope's bodies on `cls`, standing inside
  // the scopes `around` chains, the nearest first.
  [[nodiscard]] auto WithinScopes(
      const EnclosingClass& cls, const ScopeChainNode* around) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.current_class = cls;
    next.outer_classes = around;
    return next;
  }

  // Enters a scope the construct lowered below is written in.
  [[nodiscard]] auto WithScopeName(const hir::FixedName& name) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.scope_name = &name;
    return next;
  }

  // Starts the walk of the bodies of a scope that arms what `places` gathers.
  [[nodiscard]] auto WithSampledPlaces(SampledPlaces& places) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.sampled_places = &places;
    return next;
  }

  // What the scope whose bodies are being lowered arms for its sampled reads.
  [[nodiscard]] auto SampledPlacesOfScope() const -> SampledPlaces& {
    if (sampled_places == nullptr) {
      throw InternalError(
          "WalkFrame::SampledPlacesOfScope: a sampled read is lowered outside "
          "any scope that arms what it reads -- please report this as a bug");
    }
    return *sampled_places;
  }

  // Starts the walk of the bodies of a class whose objects keep what
  // `properties` gathers.
  [[nodiscard]] auto WithSampledProperties(SampledProperties& properties) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.sampled_properties = &properties;
    return next;
  }

  // What the class whose bodies are being lowered has its objects keep for
  // its sampled reads.
  [[nodiscard]] auto SampledPropertiesOfClass() const -> SampledProperties& {
    if (sampled_properties == nullptr) {
      throw InternalError(
          "WalkFrame::SampledPropertiesOfClass: a sampled read of a property "
          "is lowered outside the bodies of any class -- please report this "
          "as a bug");
    }
    return *sampled_properties;
  }

  // The class at `hops` -- 0 is the one being written, N climbs N steps out --
  // and the identity it was minted under. One answer, because a member
  // reference needs both: the declaration to read the member's type off, and
  // the owner to qualify the target with.
  [[nodiscard]] auto EnclosingClassAtHops(mir::EnclosingHops raw_hops) const
      -> EnclosingClass {
    const mir::EnclosingHops hops{raw_hops.value + StructuralBaseHops()};
    if (hops.value == 0) {
      if (current_class.cls == nullptr) {
        throw InternalError(
            "WalkFrame::EnclosingClassAtHops: no current class");
      }
      return current_class;
    }
    const ScopeChainNode* node = outer_classes;
    for (std::uint32_t step = 1; step < hops.value && node != nullptr; ++step) {
      node = node->parent;
    }
    if (node == nullptr) {
      throw InternalError(
          "WalkFrame::EnclosingClassAtHops: hops exceed chain depth");
    }
    return node->outer;
  }

  // How many steps out of the scope this body counts from the class its unit
  // is rooted at sits, which is what a body reaching a member of its unit
  // instance names. The outer chain starts empty and grows one node per class
  // the walk opens, so its depth is the distance from the current class; a
  // body of a class an instance declares counts from that instance, which is
  // that many steps nearer.
  [[nodiscard]] auto HopsToUnitRoot() const -> mir::EnclosingHops {
    std::uint32_t hops = 0;
    for (const ScopeChainNode* node = outer_classes; node != nullptr;
         node = node->parent) {
      ++hops;
    }
    return mir::EnclosingHops{hops - StructuralBaseHops()};
  }

  // An initializer may make a function call, so a body running as one may run
  // before the design activates unless its only callers are known not to.
  [[nodiscard]] auto WithRunsAsFunctionCall(bool as_function_call) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.runs_as_function_call = as_function_call;
    next.may_run_before_activation = as_function_call;
    return next;
  }

  [[nodiscard]] auto WithMayRunBeforeActivation(bool may_run) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.may_run_before_activation = may_run;
    return next;
  }

  [[nodiscard]] auto WithEvaluationContext(EvaluationContext context) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.evaluation_context = context;
    return next;
  }

  // The report the evaluation being lowered states the places it reaches in,
  // where it is one that does.
  [[nodiscard]] auto ReportingTo() const -> std::optional<mir::LocalId> {
    return std::visit(
        Overloaded{
            [](PotentiallyEvaluated) -> std::optional<mir::LocalId> {
              return std::nullopt;
            },
            [](const ReportingEvaluation& reporting)
                -> std::optional<mir::LocalId> { return reporting.report; },
            [](ConstantEvaluated) -> std::optional<mir::LocalId> {
              return std::nullopt;
            },
            [](ImmediateFunctionContext) -> std::optional<mir::LocalId> {
              return std::nullopt;
            }},
        evaluation_context);
  }

  // Whether the body being lowered is the form a function runs for a constant
  // function call, which leaves out what acts on anything but its value.
  [[nodiscard]] auto IsImmediateFunctionContext() const -> bool {
    return std::visit(
        Overloaded{
            [](PotentiallyEvaluated) { return false; },
            [](ReportingEvaluation) { return false; },
            [](ConstantEvaluated) { return false; },
            [](ImmediateFunctionContext) { return true; }},
        evaluation_context);
  }

  [[nodiscard]] auto WithArgumentsEvaluatedEarlier(
      const ArgumentsEvaluatedEarlier* arguments) const -> WalkFrame {
    WalkFrame next = *this;
    next.arguments_evaluated_earlier = arguments;
    return next;
  }

  [[nodiscard]] auto WithBoundExprs(std::span<const BoundExpr> bound) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.bound_exprs = bound;
    return next;
  }

  // Whether `expr` is bound to a value here, so that a walk taking an
  // expression apart stops at it, as it stops at any operand it does not take
  // apart.
  [[nodiscard]] auto Binds(hir::ExprId expr) const -> bool {
    return std::ranges::contains(bound_exprs, expr, &BoundExpr::expr);
  }

  [[nodiscard]] auto WithPriorTicks(std::span<const hir::ExprId> through) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.prior_ticks = through;
    // Back at the current step, nothing is a default any more.
    if (through.empty()) next.default_sampled_value = false;
    return next;
  }

  [[nodiscard]] auto WithDefaultSampledValue() const -> WalkFrame {
    WalkFrame next = *this;
    next.default_sampled_value = true;
    return next;
  }

  // This frame where the walk goes on to an expression another body holds, as a
  // procedure's reaches one of the scope it stands in. What is bound, evaluated
  // earlier or read as of an earlier tick is named by the ids of the body the
  // walk leaves, which name other expressions in the one it enters.
  [[nodiscard]] auto EnteringAnotherBody() const -> WalkFrame {
    return WithArgumentsEvaluatedEarlier(nullptr)
        .WithBoundExprs({})
        .WithPriorTicks({});
  }

  [[nodiscard]] auto WithReadsAsOf(ReadsAsOf when) const -> WalkFrame {
    WalkFrame next = *this;
    next.reads_as_of = when;
    return next;
  }

  [[nodiscard]] auto WithBlock(mir::Block* block) const -> WalkFrame {
    WalkFrame next = *this;
    next.current_block = block;
    return next;
  }

  // Enters the lowering of what the source wrote at `span`.
  [[nodiscard]] auto WithSpan(source::SpanId span) const -> WalkFrame {
    WalkFrame next = *this;
    next.span = span;
    return next;
  }

  // Builds into the current block, from the piece of source being lowered.
  [[nodiscard]] auto Builder() const -> mir::Builder {
    if (current_block == nullptr) {
      throw InternalError("WalkFrame::Builder: no current block");
    }
    return {*current_block, span};
  }

  // Enters the index or a bound of a select taken from `queue`, which outlives
  // the descent on the caller's stack.
  [[nodiscard]] auto WithSelectedQueue(const SettledPath* queue) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.selected_queue = queue;
    return next;
  }

  // Enters statements the source wrote.
  [[nodiscard]] auto WithSourceStatements() const -> WalkFrame {
    WalkFrame next = *this;
    next.in_source_statements = true;
    return next;
  }

  // Enters the body of a loop `preheader` holds.
  [[nodiscard]] auto WithLoopPreheader(mir::Block* preheader) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.loop_preheader = preheader;
    return next;
  }

  // Enters the body of `loop`, which a `break` there leaves by naming it.
  [[nodiscard]] auto WithBreakLeaving(BreakTarget& loop) const -> WalkFrame {
    WalkFrame next = WithLoopPreheader(current_block);
    next.break_leaves = &loop;
    next.continue_leaves = nullptr;
    next.loop_normal_cleanups = normal_cleanups;
    return next;
  }

  // Enters `body`, the source's body of the loop entered last, which a
  // `continue` there leaves by naming it.
  [[nodiscard]] auto WithContinueLeaving(BreakTarget& body) const -> WalkFrame {
    WalkFrame next = *this;
    next.continue_leaves = &body;
    return next;
  }

  // Enters a scope that owes `cleanup` on its normal ways out.
  [[nodiscard]] auto WithNormalCleanup(const NormalCleanup& cleanup) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.normal_cleanups = &cleanup;
    return next;
  }

  // Enters code running in an activation of its own, which stands inside no
  // named scope yet.
  [[nodiscard]] auto WithActivation(OwnActivation own) const -> WalkFrame {
    WalkFrame next = *this;
    next.activation = own;
    next.named_scopes = nullptr;
    return next;
  }

  // Enters the named scope `scope`.
  [[nodiscard]] auto WithNamedScope(const NamedScopeAround& scope) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.named_scopes = &scope;
    return next;
  }

  [[nodiscard]] auto WithConstraintProblem(mir::LocalId problem) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.constraint_problem = problem;
    return next;
  }

  [[nodiscard]] auto WithRandomizedObject(mir::LocalId object) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.randomized_object = object;
    return next;
  }

  [[nodiscard]] auto WithBindings(CallableBindings* callable_bindings) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.bindings = callable_bindings;
    // A label is one body's, so no break of another body leaves a loop of
    // this one, which LRM 12.8 forbids across a fork-join block as well; nor
    // does any jump of it leave a block of this one. A body is an activation of
    // its own as well. The report an evaluation hands on is a variable of the
    // body holding it, so a body of its own starts outside any evaluation, and
    // whoever makes one run within one says so.
    next.break_leaves = nullptr;
    next.continue_leaves = nullptr;
    next.loop_preheader = nullptr;
    next.normal_cleanups = nullptr;
    next.loop_normal_cleanups = nullptr;
    next.activation = std::nullopt;
    next.named_scopes = nullptr;
    next.evaluation_context = PotentiallyEvaluated{};
    return next;
  }

  // Enters a body of a class the enclosing structural scope declares, stating
  // how that body reaches the instance it counts from.
  [[nodiscard]] auto WithStructuralBase(StructuralBase base) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.structural_base = std::move(base);
    return next;
  }

  // Enters a body of a class with run-time classes, stating how it holds the
  // one it runs as.
  [[nodiscard]] auto WithOwnRunTimeClass(OwnRunTimeClass held) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.own_run_time_class = held;
    return next;
  }

  // Enters a body of a class whose code names `members`, which its run-time
  // class resolves.
  [[nodiscard]] auto WithResolvedMembers(
      const hir::ResolvedMembers& members) const -> WalkFrame {
    WalkFrame next = *this;
    next.resolved_members = &members;
    return next;
  }

  [[nodiscard]] auto ResolvedMembers() const -> const hir::ResolvedMembers& {
    if (resolved_members == nullptr) {
      throw InternalError(
          "WalkFrame::ResolvedMembers: a body of no class names a member a "
          "run-time class resolves -- please report this as a bug");
    }
    return *resolved_members;
  }
};

// Where the owner of a cell that outlives every activation brings it up. Any
// initializer of the design may reach any such cell, through a call into the
// instance holding it, and the standard fixes no order among initializers (LRM
// 10.5), so everything but the LRM 10.5 value is in place before the first
// initializer runs, wherever that one stands:
//
// - `construct` makes the cell what it is: its declared representation, its
//   type's value (LRM Table 6-7), and what it is fixed to stand for when the
//   program is compiled.
// - `resolve` makes it known to the run where the run finds it by where it
//   stands in the hierarchy, as an assertion control task finds a control
//   (LRM 20.11).
// - `value` stores what the source assigned it (LRM 10.5).
//
// An instance's `construct` is its constructor and its `resolve` its resolve
// entry, each run for the whole tree before any scope initializes; a
// namespace's are both its install, which the design root's constructor runs
// for every namespace. The phases travel together wherever a cell comes up,
// so they cross as one value.
struct StorageBringUp {
  WalkFrame construct;
  WalkFrame resolve;
  WalkFrame value;
};

}  // namespace lyra::lowering::hir_to_mir

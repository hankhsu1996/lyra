#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <map>
#include <optional>
#include <ranges>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/hash.hpp"
#include "lyra/base/id.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/clocking_event_id.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/expression_arenas.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/resolved_members.hpp"
#include "lyra/hir/resolved_method.hpp"
#include "lyra/hir/resolved_value_id.hpp"
#include "lyra/hir/run_time_class_reference.hpp"
#include "lyra/hir/structural_hops.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/hir/with_clause_depth.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/support/def_path.hpp"

namespace slang::ast {
class AssertionInstanceExpression;
class ClassType;
class ClockingBlockSymbol;
class DisableIffAssertionExpr;
class Expression;
class HierarchicalReference;
class SignalEventControl;
class Symbol;
class Scope;
class Statement;
class ValueSymbol;
class VariableSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// Lowering-only identity for a structural scope on the walk. Monotonically
// assigned by UnitLowerer when a scope is entered; never reused; never
// stored in HIR. Used to compute structural hops between scopes.
using ScopeFrameId = base::Id<struct ScopeFrameIdTag>;

// The clocking event of a clocking block of another instance, which clocks a
// sequence or property the block declares (LRM 14.13, 16.16). That instance
// publishes the event, and the sequence and property instances the clock was
// met within say which one it is.
struct ClockOfAnotherInstance {
  const slang::ast::ClockingBlockSymbol* block;
};

struct ExpansionInstance;

// The expression gating a clock whose ticks `$past` counts (LRM 16.9.3), with
// the sequence and property instances the call was written within, outermost
// first.
struct ClockGate {
  const slang::ast::Expression* expression;
  std::vector<ExpansionInstance> written_within;
};

// One entry of a clocking event's list (LRM 9.4.2.1): an event the source
// wrote, or the clocking event of another instance's clocking block, whose own
// events that instance publishes. The sequence and property instances it was
// written within go with it, outermost first, since what its names bind to
// depends on them and the clock is read outside them too: an action block
// counts ticks of a clock a deeper instance names. A gated entry ticks where
// its gate holds beside the qualifier the source gave it, as an `iff` does.
struct ClockEntry {
  std::variant<const slang::ast::SignalEventControl*, ClockOfAnotherInstance>
      event;
  std::vector<ExpansionInstance> written_within;
  std::optional<ClockGate> gate;
};

// A clocking event in force (LRM 16.9.3, 16.16), as the events it stands for:
// one written `$inferred_clock` stands for those of the clock it names (LRM
// 16.14.7).
using ClockingEvent = std::vector<ClockEntry>;

// An assertion while its property is still being walked: what the parts of the
// property state about the whole of it, wherever in it they stand.
struct OpenAssertion {
  // The clocks named so far, each distinct one once, and which of them each
  // clocking event of the enclosing scope is.
  base::Arena<hir::ClockingEvent, hir::AssertionClockId> clocks;
  std::map<hir::ClockingEventId, hir::AssertionClockId> clock_of_event;
  // The one `disable iff` written over the whole property, null where none is,
  // and the disable condition in force, once met.
  const slang::ast::DisableIffAssertionExpr* disable_clause = nullptr;
  std::optional<hir::DisableCondition> disable;
};

// A named sequence or property instance whose body is being lowered, and the
// clock in force where the instance stands, which a `$inferred_clock` among
// its formals' defaults stands for (LRM 16.14.7); none where no clock is. The
// instance carries its declaration, the actual arguments its body was expanded
// with, and the hierarchical name it reached its declaration by, where it named
// one: a name the body writes binds in the scope declaring it, which is the
// scope that name reached, or in one around that (LRM 16.8, 11.12).
struct ExpansionInstance {
  const slang::ast::AssertionInstanceExpression* instance = nullptr;
  std::optional<ClockingEvent> clock;
};

// The class a covergroup's body is embedded in (LRM 19.4), and the variable of
// that body holding the object embedding it.
struct CovergroupEmbedding {
  const slang::ast::ClassType* cls = nullptr;
  hir::ProceduralVarId object;
};

// A class a specialization names, and which of its run-time classes is meant
// where it has any: two types may be of one class and differ in their instances
// alone (LRM 6.22, 8.25).
struct NamedClass {
  hir::ClassId cls;
  std::optional<hir::RunTimeClassReference> run_time_class;

  auto operator==(const NamedClass&) const -> bool = default;
  struct Hash {
    auto operator()(const NamedClass& named) const -> std::size_t {
      std::size_t seed = std::hash<hir::ClassId>{}(named.cls);
      if (named.run_time_class.has_value()) {
        base::HashCombine(
            seed, hir::RunTimeClassReferenceHash{}(*named.run_time_class));
      }
      return seed;
    }
  };
};

// A method of the class `of` by the name it is declared under, or its
// constructor where there is no name.
struct MethodOfClass {
  NamedClass of;
  std::optional<std::string> name;

  auto operator==(const MethodOfClass&) const -> bool = default;
  struct Hash {
    auto operator()(const MethodOfClass& method) const -> std::size_t {
      std::size_t seed = NamedClass::Hash{}(method.of);
      base::HashField(seed, method.name);
      return seed;
    }
  };
};

// A static property of the class `of` by its name within it.
struct StaticOfClass {
  NamedClass of;
  support::QualifiedName name;

  auto operator==(const StaticOfClass&) const -> bool = default;
  struct Hash {
    auto operator()(const StaticOfClass& property) const -> std::size_t {
      std::size_t seed = NamedClass::Hash{}(property.of);
      base::HashField(seed, property.name);
      return seed;
    }
  };
};

// What the code of the specialization `of` leaves to the specialization to
// settle (LRM 8.25): of the classes of other units, each that it creates an
// object of or casts to, each static method or constructor of one that it calls
// and each static property of one that it names; and of the value parameters
// the specialization declares, each that it reads whose value differs between
// the specializations running this code. Each is held once however often it is
// named, at the position the code names it by. `relied_on` is what the code
// relies on of each such method and property, at the same position.
struct ResolvedBySpecialization {
  const slang::ast::ClassType* of = nullptr;
  base::Interner<NamedClass, hir::ResolvedDefinitionId, NamedClass::Hash>
      definitions;
  base::Interner<MethodOfClass, hir::ResolvedMethodId, MethodOfClass::Hash>
      methods;
  base::Interner<StaticOfClass, hir::ResolvedStaticId, StaticOfClass::Hash>
      statics;
  base::Interner<
      const slang::ast::ValueSymbol*, hir::ResolvedValueId,
      std::hash<const slang::ast::ValueSymbol*>>
      values;
  hir::ResolvedMembers relied_on;
};

// The operand of a synchronous drive's target that names the clockvar, and what
// the drive writes where it stands: the output's driving variable (LRM 14.16).
struct DrivenClockvar {
  const slang::ast::Expression* operand = nullptr;
  hir::Expr written;
};

// A procedural scope while its own contents are still being walked. Its
// identity is already settled -- a scope a name can reach from elsewhere is
// minted before any body lowers, so a `disable` naming a block or task
// (LRM 9.6.2) resolves whichever body lowers first -- but which scopes nest
// inside it is known only once its subtree is finished; until then that lives
// here, on the stack frame that opened it.
struct OpenProceduralScope {
  OpenProceduralScope(
      hir::ProceduralScopeId id, hir::ProceduralScopeKind kind,
      std::optional<std::string> source_name,
      const slang::ast::Statement* labelled = nullptr)
      : id(id),
        kind(kind),
        source_name(std::move(source_name)),
        labelled(labelled) {
  }

  hir::ProceduralScopeId id;
  hir::ProceduralScopeKind kind;
  // Absent when the source named nothing; the stand-in is settled at sealing.
  std::optional<std::string> source_name;
  // The one statement a named `begin` / `end` holds, which LRM 9.3.5 makes the
  // statement written under the block's name as its label; null where the
  // scope is no such block.
  const slang::ast::Statement* labelled;
  // Never supplied by whoever opens the scope: each fills in as the walk
  // descends.
  std::vector<hir::ProceduralVarId> declarations;
  std::vector<hir::ControlledAssertionId> controlled_assertions;
  std::vector<hir::ProceduralScopeId> children;
};

// Per-recursion traversal context for AST-to-HIR. Carried by value through
// every dispatcher method and per-kind handler. Push/pop discipline: entering
// a deeper structural scope or a procedural body constructs a new frame with
// the corresponding pointer pushed and the structural chain extended; the
// caller's frame is unchanged when the recursion returns.
//
// Walk-invariant facts (the unit being built, builtins) live on the Lowerer
// class, not here. WalkFrame holds only state that genuinely changes from one
// recursion to the next.
//
// The write target for the current handler is reached through
// `current_structural_scope` (inside a structural-scope task) or
// `current_procedural_body` (inside a process or subroutine task). Exactly
// one is non-null at any walker entry, determined by the surrounding Lowerer
// context. Handlers writing into a nested scope go through these pointers;
// writes to the root output go through narrow methods on `UnitLowerer`
// (interning a type for dedup, etc.).
struct WalkFrame {
  // The structural-scope nesting chain. Each entry is a ScopeFrameId minted
  // by UnitLowerer when a scope is entered. Used to compute structural
  // hops: HopsTo(target) walks back to find target in the chain.
  std::vector<ScopeFrameId> structural_chain;

  // The reader's position in slang's elaborated hierarchy: the slang scope of
  // the innermost structural scope on the chain. The structural_chain gives
  // hops only within this compilation unit; this locates the reader in the
  // whole-design hierarchy (across unit boundaries at the InstanceBody
  // transition), so a reference route to any target -- including one that
  // climbs out of this unit -- is computed as a reader-to-target relationship
  // rather than reclassified from a lexical form. Null before the root scope
  // is entered.
  const slang::ast::Scope* reader_scope = nullptr;

  // The code the expressions being lowered are of, a body's or a scope's own:
  // what every expression handler appends into. Set alongside the owning write
  // target on scope/body entry. Expression handlers reach it through `Code()`
  // and `Exprs()` and never touch the owning pointers below.
  hir::ExpressionArenas* current_code = nullptr;

  // The current sequence and property write targets, set on entry to a body,
  // which is where a concurrent assertion's trees belong, beside the
  // expressions they read.
  base::Arena<hir::SequenceExpr, hir::SequenceExprId>* current_sequence_exprs =
      nullptr;
  base::Arena<hir::PropertyExpr, hir::PropertyExprId>* current_property_exprs =
      nullptr;

  // What numbers the pieces of source the lowering's nodes name, and the
  // declaration holding the code being lowered, within which every piece met
  // here is numbered. The owner is set on entry to a structural scope, a class
  // or a body.
  source::SpanTableBuilder* numbering = nullptr;
  source::OwnerId source_owner;

  // The current structural-scope write target for member and generate handlers.
  // Set when a StructuralScope task constructs its scope on the stack and
  // entered via `WithStructuralFrame`. Null outside structural-scope handlers.
  hir::StructuralScope* current_structural_scope = nullptr;

  // The values each object of that scope is constructed with that its code
  // reads as elaboration constants, gathered for the object being lowered, one
  // per read in the order the code states the reads. Null where the code being
  // lowered is no constructed scope's -- a class's or a covergroup's, whose
  // objects are made with `new`, and a package's, which is no object a
  // construction builds -- and there the code states the value itself.
  std::vector<std::int32_t>* elaboration_constants = nullptr;

  // The registry owning the lexical procedural scopes (LRM 9.3.4) of every body
  // declared in the enclosing declaration scope -- a structural scope or a
  // class. Set on entry to either, so a body's scope tree is registered the
  // same way wherever the body was declared.
  base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>*
      current_procedural_scopes = nullptr;

  // The frontend's identity for that declaration scope. The registry above sits
  // inside a scope arena that reallocates, so its address identifies nothing
  // beyond the moment it is taken; this outlives the whole lowering.
  const slang::ast::Scope* procedural_scope_owner = nullptr;

  // The current procedural-body write target for statement and local handlers.
  // Set when a ProcessLowerer constructs its body on the stack and entered via
  // `WithProceduralBody`. Null outside a process or subroutine body.
  hir::ProceduralBody* current_procedural_body = nullptr;

  // Whether the subtree being lowered is inside a branch of a fork that does
  // not wait for it, which can go on running after the scope that forked it
  // has ended (LRM 9.3.2 Table 9-1); a fork nested in such a branch, whatever
  // it joins as, is inside it too.
  bool within_detached_branch = false;

  // Whether the subtree being lowered is the index or a slice bound of a select
  // taken from a queue, which is the one place `$` has a value (LRM 7.10.1:
  // the queue's last index).
  bool within_queue_select = false;

  // Whether the expression being lowered is read for its sampled value (LRM
  // 16.5.1): the operand of a sampled value function, or an expression of a
  // property or a sequence.
  bool reads_sampled_values = false;

  // The clock in force in the part of a concurrent assertion's property being
  // lowered, or the leading clock in its action block, which is the clock a
  // sampled value function there counts ticks of (LRM 16.9.3, by the clock flow
  // of 16.13.3). None outside them, and in the assertion's clocks and disable
  // condition, where a sampled value function writes its clock; there the
  // enclosing procedure or the scope's default clocking answers instead.
  std::optional<ClockingEvent> assertion_clock;

  // The assertion whose property is being lowered. Owned by the caller that
  // opened it; null outside a property.
  OpenAssertion* open_assertion = nullptr;

  // The sequence and property instances whose bodies enclose what is being
  // lowered, outermost first, as the front end's clock inference keeps them.
  // Empty outside an assertion.
  std::vector<ExpansionInstance> expansion_stack;

  // The iterators of the active LRM 7.12 array-method `with` clauses whose
  // bodies are being lowered, outermost first, so a clause's depth is its
  // position here and an inner body can still name an outer iterator. A
  // reference matching one resolves to that clause's `IterationBindingRef`, not
  // the procedural-var path; foreach loop variables are also slang Iterator
  // symbols, so the match is by symbol identity. Empty outside a with-clause
  // body.
  std::vector<const slang::ast::Symbol*> active_iteration_clauses;

  // Where the body is that of a covergroup a class embeds (LRM 19.4): the
  // class, and the variable of the body holding the object embedding the
  // covergroup. The covergroup's expressions name that object's members as if
  // they were written in its class, so a member named without a handle reaches
  // it through this variable. Absent everywhere else.
  std::optional<CovergroupEmbedding> embedding;
  // While the constraints and the listed arguments of a call of `randomize()`
  // made through a handle other than `this` are lowered, the variable the front
  // end gives them for the object the call randomizes: `this` names it there,
  // and every instance member the front end found in that object's class is
  // reached through it (LRM 18.7, 18.11). Null elsewhere, and for a call whose
  // object is the running method's own.
  const slang::ast::VariableSymbol* randomized_object = nullptr;

  // While the target of a synchronous drive is lowered, what its clockvar
  // stands for there. Owned by the caller lowering the drive; null elsewhere.
  const DrivenClockvar* driven_clockvar = nullptr;

  // Where a body of a class a namespace holds keeps the run-time classes it
  // references (LRM 6.22, 8.25), which the run-time class of its own class
  // resolves. Null for every other body, which stands in a scope of the design
  // hierarchy that loads them instead.
  hir::RunTimeClassReferences* run_time_class_references = nullptr;

  // Where a body of a specialization a namespace holds (LRM 8.25) keeps what it
  // leaves to the specialization to settle, so that specializations whose code
  // reads alike can share it. Null for every other body, which one lowering
  // owns.
  ResolvedBySpecialization* resolved_by_specialization = nullptr;

  // The lexical procedural scope whose contents are currently being walked.
  // Owned by the caller that opened it; null on a frame that is not inside a
  // procedural body, which is why a handler reached inside one dereferences it
  // unconditionally -- a null here is a caller bug, not a runtime branch.
  OpenProceduralScope* open_scope = nullptr;

  [[nodiscard]] auto Current() const -> ScopeFrameId {
    if (structural_chain.empty()) {
      throw InternalError("WalkFrame::Current: empty structural chain");
    }
    return structural_chain.back();
  }

  [[nodiscard]] auto Depth() const -> std::size_t {
    return structural_chain.size();
  }

  [[nodiscard]] auto HopsTo(ScopeFrameId target) const
      -> std::optional<hir::StructuralHops> {
    std::uint32_t hops = 0;
    for (const auto frame : structural_chain | std::views::reverse) {
      if (frame == target) {
        return hir::StructuralHops{.value = hops};
      }
      ++hops;
    }
    return std::nullopt;
  }

  // The piece of source at `span`, numbered within the declaration whose code
  // is being lowered.
  [[nodiscard]] auto InternSpan(source::Span span) const -> source::SpanId {
    if (numbering == nullptr) {
      throw InternalError(
          "WalkFrame::InternSpan: no lowering numbers the source");
    }
    return numbering->Intern(source_owner, span);
  }

  // The arenas of the code being lowered, which hold what its expressions
  // name.
  [[nodiscard]] auto Code() const -> hir::ExpressionArenas& {
    if (current_code == nullptr) {
      throw InternalError("WalkFrame::Code: no code is being lowered");
    }
    return *current_code;
  }

  // The expressions of that code, which every expression handler adds its
  // sub-expressions to.
  [[nodiscard]] auto Exprs() const -> base::Arena<hir::Expr, hir::ExprId>& {
    return Code().exprs;
  }

  [[nodiscard]] auto SequenceExprs() const
      -> base::Arena<hir::SequenceExpr, hir::SequenceExprId>& {
    if (current_sequence_exprs == nullptr) {
      throw InternalError("WalkFrame::SequenceExprs: no sequence write target");
    }
    return *current_sequence_exprs;
  }

  [[nodiscard]] auto PropertyExprs() const
      -> base::Arena<hir::PropertyExpr, hir::PropertyExprId>& {
    if (current_property_exprs == nullptr) {
      throw InternalError("WalkFrame::PropertyExprs: no property write target");
    }
    return *current_property_exprs;
  }

  // The registry a body's lexical scopes are sealed into. Every frame that
  // lowers procedural-body content has one; reaching it without one is a caller
  // bug.
  [[nodiscard]] auto ProceduralScopes() const
      -> base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>& {
    if (current_procedural_scopes == nullptr) {
      throw InternalError(
          "WalkFrame::ProceduralScopes: no procedural-scope write target");
    }
    return *current_procedural_scopes;
  }

  // Points the frame at the declaration scope that owns the procedural scopes
  // of the bodies lowered below it. Called on entry to a structural scope and
  // on entry to a class, the two declaration scopes that own bodies. `owner`
  // names that scope as the frontend does, which is what a body compares
  // against before it may carry an identity minted elsewhere.
  [[nodiscard]] auto WithProceduralScopeOwner(
      const slang::ast::Scope* owner,
      base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>* scopes)
      const -> WalkFrame {
    WalkFrame next = *this;
    next.procedural_scope_owner = owner;
    next.current_procedural_scopes = scopes;
    return next;
  }

  [[nodiscard]] auto WithRunTimeClassReferences(
      hir::RunTimeClassReferences* references) const -> WalkFrame {
    WalkFrame next = *this;
    next.run_time_class_references = references;
    return next;
  }

  [[nodiscard]] auto WithResolvedBySpecialization(
      ResolvedBySpecialization* resolved) const -> WalkFrame {
    WalkFrame next = *this;
    next.resolved_by_specialization = resolved;
    return next;
  }

  // The declaration scope whose registry `ProceduralScopes()` is. A body
  // reaching for a scope identity minted elsewhere asks whether this is the
  // scope that minted it.
  [[nodiscard]] auto ProceduralScopeOwner() const -> const slang::ast::Scope& {
    if (procedural_scope_owner == nullptr) {
      throw InternalError(
          "WalkFrame::ProceduralScopeOwner: no procedural-scope write target");
    }
    return *procedural_scope_owner;
  }

  // Pushes a new structural scope onto the chain and makes it the write
  // target. The scope is owned by the caller's stack frame (typically a
  // Lowerer's Run); this frame just borrows it for the duration of the walk.
  // The scope's own expressions go into the scope's arenas, so no caller can
  // pair one scope with another's. `owner` is the scope's declaration, within
  // which the scope's pieces of source are numbered.
  // `elaboration_constants` is the object's own, null where the scope is no
  // constructed object's.
  [[nodiscard]] auto WithStructuralFrame(
      ScopeFrameId child_frame, const slang::ast::Scope* slang_scope,
      hir::StructuralScope* scope, source::OwnerId owner,
      std::vector<std::int32_t>* elaboration_constants) const -> WalkFrame {
    WalkFrame next = *this;
    next.structural_chain.push_back(child_frame);
    next.reader_scope = slang_scope;
    next.current_structural_scope = scope;
    next.current_code = &scope->code;
    next.source_owner = owner;
    next.elaboration_constants = elaboration_constants;
    return next;
  }

  // Positions a class's bodies in the structural nesting of the scope that
  // declares the class. A class is a scope of the name tree (LRM 23.9), so its
  // bodies resolve an outward name against the same chain a process of that
  // scope resolves it against; the chain's innermost entry is that scope,
  // which is the instance the class's declaration is replicated with (LRM
  // 6.22). No structural write target is set: a class body writes into the
  // class's own arenas, never into a scope's, and is constructed with none of
  // the scope's values.
  [[nodiscard]] auto WithDeclaringScope(
      std::vector<ScopeFrameId> chain,
      const slang::ast::Scope* slang_scope) const -> WalkFrame {
    WalkFrame next = *this;
    next.structural_chain = std::move(chain);
    next.reader_scope = slang_scope;
    next.elaboration_constants = nullptr;
    return next;
  }

  // Numbers what is met from here within `owner`, a declaration entered with no
  // structural scope or procedural body of its own -- a class. Each member the
  // class declares is an owner of its own, and what the class has without
  // declaring it is numbered in the class.
  [[nodiscard]] auto WithSourceOwner(source::OwnerId owner) const -> WalkFrame {
    WalkFrame next = *this;
    next.source_owner = owner;
    return next;
  }

  // Makes a procedural body the write target, for the whole of a process or
  // subroutine walk: nested control flow does not push a second body, because
  // HIR's procedural body is flat. The body's expressions go into the body's
  // own arenas. `owner` is the declaration the body is the code
  // of: the process, subroutine, constraint block, covergroup or assertion, or
  // the class for a body the class has without declaring it.
  [[nodiscard]] auto WithProceduralBody(
      hir::ProceduralBody* body, source::OwnerId owner) const -> WalkFrame {
    WalkFrame next = *this;
    next.source_owner = owner;
    next.current_procedural_body = body;
    next.current_code = &body->code;
    next.current_sequence_exprs = &body->sequence_exprs;
    next.current_property_exprs = &body->property_exprs;
    return next;
  }

  // Enters a branch its fork does not wait for, and everything nested in it.
  [[nodiscard]] auto WithinDetachedBranch() const -> WalkFrame {
    WalkFrame next = *this;
    next.within_detached_branch = true;
    return next;
  }

  // Enters the index or a slice bound of a select taken from a queue.
  [[nodiscard]] auto WithinQueueSelect() const -> WalkFrame {
    WalkFrame next = *this;
    next.within_queue_select = true;
    return next;
  }

  // Enters a subtree in which `$` is not a queue's last index even under a
  // queue select: a bound of a value range (LRM 11.4.13).
  [[nodiscard]] auto OutsideQueueSelect() const -> WalkFrame {
    WalkFrame next = *this;
    next.within_queue_select = false;
    return next;
  }

  // Enters an expression read for its sampled value.
  [[nodiscard]] auto ReadingSampledValues() const -> WalkFrame {
    WalkFrame next = *this;
    next.reads_sampled_values = true;
    return next;
  }

  // Enters an expression read as it is now, even inside one read for its
  // sampled value: the operand of a constant cast, or the event whose triggered
  // state is read (LRM 16.5.1).
  [[nodiscard]] auto ReadingCurrentValues() const -> WalkFrame {
    WalkFrame next = *this;
    next.reads_sampled_values = false;
    return next;
  }

  // Enters a part of a concurrent assertion's property that `clock` flows into,
  // or its action block where `clock` leads it.
  [[nodiscard]] auto WithAssertionClock(
      const std::optional<ClockingEvent>& clock) const -> WalkFrame {
    WalkFrame next = *this;
    next.assertion_clock = clock;
    return next;
  }

  // Enters the property of an assertion the caller just opened.
  [[nodiscard]] auto WithOpenAssertion(OpenAssertion* assertion) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.open_assertion = assertion;
    return next;
  }

  // Enters the body of `instance`, standing where `clock` is in force.
  [[nodiscard]] auto WithExpansionInstance(
      const slang::ast::AssertionInstanceExpression& instance,
      const std::optional<ClockingEvent>& clock) const -> WalkFrame {
    WalkFrame next = *this;
    next.expansion_stack.push_back(
        ExpansionInstance{.instance = &instance, .clock = clock});
    return next;
  }

  // The depth of a `with` clause whose body is lowered in this frame's place:
  // one past every clause enclosing it.
  [[nodiscard]] auto NestedClauseDepth() const -> hir::WithClauseDepth {
    return hir::WithClauseDepth{
        .value = static_cast<std::uint32_t>(active_iteration_clauses.size())};
  }

  // Marks a `with` clause whose iterator is `element` active while its body
  // subtree is lowered (LRM 7.12.4), one deeper than every clause enclosing it.
  // Pushed so a clause nested in the body sees every enclosing clause.
  [[nodiscard]] auto WithIterationClause(
      const slang::ast::Symbol& element) const -> WalkFrame {
    WalkFrame next = *this;
    next.active_iteration_clauses.push_back(&element);
    return next;
  }

  [[nodiscard]] auto WithRandomizedObject(
      const slang::ast::VariableSymbol* object) const -> WalkFrame {
    WalkFrame next = *this;
    next.randomized_object = object;
    return next;
  }

  // Enters the target of a synchronous drive, which names its clockvar as
  // `driven` says.
  [[nodiscard]] auto WithDrivenClockvar(const DrivenClockvar& driven) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.driven_clockvar = &driven;
    return next;
  }

  // The active clause whose iterator is the given symbol, if any. Both an
  // element read (`item`) and an index read (`item.index`, keyed by its
  // receiver) resolve their clause through this.
  [[nodiscard]] auto FindIterationClause(const slang::ast::Symbol& sym) const
      -> std::optional<hir::WithClauseDepth> {
    for (std::size_t depth = 0; depth < active_iteration_clauses.size();
         ++depth) {
      if (active_iteration_clauses[depth] == &sym) {
        return hir::WithClauseDepth{.value = static_cast<std::uint32_t>(depth)};
      }
    }
    return std::nullopt;
  }

  // Descends into a scope the caller just opened, so declarations and nested
  // scopes reached below attach to it rather than to the one it nests in.
  [[nodiscard]] auto WithOpenScope(OpenProceduralScope* scope) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.open_scope = scope;
    return next;
  }

  [[nodiscard]] auto WithEmbedding(CovergroupEmbedding embedded) const
      -> WalkFrame {
    WalkFrame next = *this;
    next.embedding = embedded;
    return next;
  }

  // The scope the current handler's declarations belong to.
  [[nodiscard]] auto OpenScope() const -> OpenProceduralScope& {
    if (open_scope == nullptr) {
      throw InternalError("WalkFrame::OpenScope: no open procedural scope");
    }
    return *open_scope;
  }

  // Fills a finished scope's contents into the identity minted for it and hangs
  // it under the scope it nests in, which is the one this frame still has open.
  // Called on the frame that was current *before* the scope opened, so being
  // defined and being reachable from the enclosing scope are one step and
  // neither can be forgotten. A body root has no enclosing scope and is simply
  // defined.
  [[nodiscard]] auto SealScope(OpenProceduralScope scope) const
      -> hir::ProceduralScopeId {
    ProceduralScopes().Define(
        scope.id,
        hir::ProceduralScopeDecl{
            .kind = scope.kind,
            .source_name = std::move(scope.source_name),
            .declarations = std::move(scope.declarations),
            .controlled_assertions = std::move(scope.controlled_assertions),
            .child_scopes = std::move(scope.children)});
    if (open_scope != nullptr) {
      open_scope->children.push_back(scope.id);
    }
    return scope.id;
  }
};

}  // namespace lyra::lowering::ast_to_hir

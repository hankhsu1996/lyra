#pragma once

#include <cstdint>
#include <optional>
#include <variant>
#include <vector>

#include "lyra/base/id.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/case_keyword.hpp"
#include "lyra/hir/constraint_id.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/pattern_id.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/takeover_level.hpp"

namespace lyra::hir {

struct StmtIdTag {
  static constexpr bool kStableWithinBody = true;
};
using StmtId = base::Id<StmtIdTag>;

struct EmptyStmt {
  auto operator==(const EmptyStmt&) const -> bool = default;
};

// The SystemVerilog point of declaration, which is what its position in the
// statement stream marks. What is declared -- including the declaration
// assignment -- is the declaration's own content; this statement names it.
struct VarDeclStmt {
  ProceduralVarId var = {};

  auto operator==(const VarDeclStmt&) const -> bool = default;
};

struct ExprStmt {
  ExprId expr;

  auto operator==(const ExprStmt&) const -> bool = default;
};

// A `begin ... end` (LRM 9.3.4): statements run in sequence in a lexical
// declaration scope. It always has one. Whether the source named it, and
// whether it declares anything, are properties recorded on the scope -- never
// reasons for the scope to be absent -- so a block with no name and no
// declaration is the same shape as one with both. The scope record holds the
// block's segment name, its direct declarations, and the scopes nested inside
// it; runtime addressability is a separate axis on that record.
struct BlockStmt {
  std::vector<StmtId> statements;
  ProceduralScopeId scope;

  auto operator==(const BlockStmt&) const -> bool = default;
};

// LRM 9.3.2 Table 9-1: which join keyword controls when the forking process
// resumes.
enum class JoinMode : std::uint8_t {
  kAll,
  kAny,
  kNone,
};

// LRM 9.3.2 parallel block. `declarations` are the fork's
// block_item_declarations (VarDeclStmt) -- variables of the fork's scope,
// initialized at block entry before any branch spawns and shared by every
// branch; they precede the parallel statements in the fork's scope. Each branch
// in `branches` is a statement run as its own concurrent process; `mode` sets
// when the parent resumes. `scope` is the lexical declaration scope the fork
// opens, which owns the variables those declarations declare.
struct ForkStmt {
  JoinMode mode;
  std::vector<StmtId> declarations;
  std::vector<StmtId> branches;
  ProceduralScopeId scope;

  auto operator==(const ForkStmt&) const -> bool = default;
};

enum class UniquePriorityCheck : std::uint8_t {
  kUnique,
  kUnique0,
  kPriority,
};

// A qualified statement's check, and the statement as the assertion control
// tasks select its violation reports (LRM 12.4.2, 20.11).
struct QualifiedCheck {
  UniquePriorityCheck keyword;
  ControlledAssertionId control;

  auto operator==(const QualifiedCheck&) const -> bool = default;
};

// LRM 12.4 / 12.6.2. `conditions` is the predicate's clause sequence, always
// at least one entry; a plain `if (expr)` is the single pattern-free clause.
struct IfStmt {
  std::vector<ConditionClause> conditions;
  StmtId then_stmt;
  std::optional<StmtId> else_stmt;
  std::optional<QualifiedCheck> check;

  auto operator==(const IfStmt&) const -> bool = default;
};

struct CaseItem {
  std::vector<ExprId> labels;
  StmtId stmt;

  auto operator==(const CaseItem&) const -> bool = default;
};

// LRM 12.5.4 `case (e) inside`: each label is tested for whether the selector
// is a member of it, as `inside` tests (LRM 11.4.13).
struct CaseInside {
  auto operator==(const CaseInside&) const -> bool = default;
};

// How a case statement tests each label against its selector: compared as its
// keyword compares two values, or for membership (LRM 12.5.4).
using CaseLabelTest = std::variant<CaseKeyword, CaseInside>;

// The forms of LRM 12.5 share one shape -- the selector evaluated once, the
// labels tried in order, the first match taken, an optional default -- and
// differ only in how a label is tested.
struct CaseStmt {
  CaseLabelTest label_test;
  ExprId condition;
  std::vector<CaseItem> items;
  std::optional<StmtId> default_stmt;
  std::optional<QualifiedCheck> check;

  auto operator==(const CaseStmt&) const -> bool = default;
};

// LRM 12.6.1 pattern-matching case item: a pattern plus an optional Boolean
// filter (the `&&& filter` suffix) plus the statement body. Pattern-bound
// identifiers are in scope for the filter and the body.
struct PatternCaseItem {
  PatternId pattern = {};
  std::optional<ExprId> filter;
  StmtId stmt = {};

  auto operator==(const PatternCaseItem&) const -> bool = default;
};

// LRM 12.6.1 pattern-matching case statement (`case (expr) matches ... /
// casez (expr) matches ... / casex (expr) matches ...`). Distinct from
// `CaseStmt` because both the per-item label shape (patterns, not
// expressions) and the per-item match semantics (a recursive match that binds
// identifiers) differ.
struct PatternCaseStmt {
  CaseKeyword keyword;
  ExprId condition;
  std::vector<PatternCaseItem> items;
  std::optional<StmtId> default_stmt;
  std::optional<QualifiedCheck> check;

  auto operator==(const PatternCaseStmt&) const -> bool = default;
};

// One item of a randcase (LRM 18.16): its weight, a self-determined integral
// expression, and the statement run when the item is taken.
struct RandCaseItem {
  ExprId weight;
  StmtId stmt;

  auto operator==(const RandCaseItem&) const -> bool = default;
};

// LRM 18.16: one of the items, taken with the probability of its weight over
// the sum of all weights, in the order the source lists them.
struct RandCaseStmt {
  std::vector<RandCaseItem> items;

  auto operator==(const RandCaseStmt&) const -> bool = default;
};

// LRM 16.2 verification directive of an immediate assertion. The two state
// different things -- an obligation the design must meet, and an assumption
// about the environment around it -- and a simulation tool checks both the same
// way, so what the directive decides is which of the two a failure names.
enum class AssertionDirective : std::uint8_t {
  kAssert,
  kAssume,
};

// When an immediate assertion's action runs relative to the step that reaches
// it (LRM 16.3, 16.4). A simple assertion runs its action inline; a deferred
// one evaluates its expression inline but holds the action for a later region
// of the same time step, to suppress reports from transient combinational
// values -- an observed (`#0`) one maturing in Observed and acting in Reactive,
// a final one maturing and acting in Postponed.
enum class AssertionTiming : std::uint8_t {
  kSimple,
  kObserved,
  kFinal,
};

// One statement of an action block (LRM 16.3), and whether running it can stop
// its process before it ends: at a delay or event control, a wait, a fork, or a
// task enable, which waits for the task to end whether or not the task then
// waits itself (LRM 9.4, 9.6, 13.3). An action run as an execution of its own
// (LRM 16.4, 16.14.1) needs a frame that outlives a stop only where it can
// stop, which the front end's statement shows and nothing later can see as
// cheaply.
struct ActionStatement {
  StmtId stmt;
  bool can_stop = false;

  auto operator==(const ActionStatement&) const -> bool = default;
};

// LRM 16.3 / 16.4 immediate assert / assume: the expression is tested where the
// statement executes, read the way the condition of a procedural if is read.
// Either arm of the action block may be omitted, and the two omissions mean
// different things -- with no pass statement a true expression runs nothing,
// while with no fail statement a false expression still reaches the tool's own
// failure report. `timing` says whether that action runs inline or is deferred
// to a later region of the time step.
struct AssertStmt {
  AssertionDirective directive;
  AssertionTiming timing;
  ExprId condition;
  std::optional<ActionStatement> pass_stmt;
  std::optional<ActionStatement> fail_stmt;

  ControlledAssertionId control;

  auto operator==(const AssertStmt&) const -> bool = default;
};

// LRM 16.3 / 16.4 immediate cover: success of the expression is a coverage
// goal, which inverts the disposition an assert has. A false expression is not
// a failure, so the grammar gives this form a single statement rather than an
// action block and there is no fail arm to carry. A deferred one holds what it
// records back with its statement, so that a value met only in passing is not
// credited (LRM 16.4).
struct CoverStmt {
  AssertionTiming timing;
  ExprId condition;
  std::optional<ActionStatement> pass_stmt;

  ControlledAssertionId control;

  auto operator==(const CoverStmt&) const -> bool = default;
};

// LRM 16.14 concurrent assert / assume, written where a procedure reaches it.
// Its enabling condition is that control arrived here, which is no function of
// the trace and so is recorded by being at this position rather than evaluated.
// Reaching the statement therefore queues an instance rather than evaluating
// the property; the instance matures in the Observed region of that time step
// and begins an attempt at the tick of the leading clock (LRM 16.14.6).
//
// Each attempt carries its own result and selects its own arm, and the two
// omissions mean what they mean for an immediate assertion -- with no pass
// statement a true result runs nothing, with no fail statement a false one
// still reaches the tool's own report. An attempt the disable condition
// preempted selects neither (LRM 16.14.1).
struct ConcurrentAssertStmt {
  AssertionDirective directive;
  PropertySpec spec;
  std::optional<ActionStatement> pass_stmt;
  std::optional<ActionStatement> fail_stmt;

  ControlledAssertionId control;

  auto operator==(const ConcurrentAssertStmt&) const -> bool = default;
};

// LRM 16.14.3 concurrent cover: the statement runs once for each attempt that
// succeeds, at most once per attempt. An attempt that does not succeed is not a
// failure, so this form has no fail arm and reaches no report.
struct ConcurrentCoverStmt {
  PropertySpec spec;
  std::optional<ActionStatement> pass_stmt;

  ControlledAssertionId control;

  auto operator==(const ConcurrentCoverStmt&) const -> bool = default;
};

// LRM 16.17 `expect`: a wait for one evaluation of the property, which the
// process reaching it starts at the next tick of the clock. The process goes on
// once that evaluation succeeds or fails, running the arm the answer selects
// first; with no else clause a failure reaches the tool's own report. A
// sequence standing as the property is read strongly (Annex F.3.4.3.1).
struct ExpectStmt {
  PropertySpec spec;
  std::optional<ActionStatement> pass_stmt;
  std::optional<ActionStatement> fail_stmt;

  ControlledAssertionId control;

  auto operator==(const ExpectStmt&) const -> bool = default;
};

// The two dispositions a concurrent assertion carries, named apart from the
// statement stream so the assertion whose enabling condition is 1 -- which a
// scope declares rather than a procedure running it -- is the same concept
// spelled once.
using ConcurrentAssertion =
    std::variant<ConcurrentAssertStmt, ConcurrentCoverStmt>;

// LRM 12.7.1 `for`. `init` holds the initialization assignments the source
// wrote in the loop's own header; a variable the header declares is a
// declaration of the implicit block around the loop, and stands there.
struct ForStmt {
  std::vector<ExprId> init;
  std::optional<ExprId> condition;
  std::vector<ExprId> step;
  StmtId body;

  auto operator==(const ForStmt&) const -> bool = default;
};

// What a constraint block states (LRM 18.5): its whole body, one constraint
// tree, which the randomization of an object of its class describes.
struct ConstraintStmt {
  ConstraintId constraints;

  auto operator==(const ConstraintStmt&) const -> bool = default;
};

// LRM 12.7.3 `foreach (array[i, , k]) body`. `array` is the array the source
// names. `loop_vars` has one entry per dimension the source's list reaches,
// outermost first, absent at a position the list leaves empty: that dimension
// is not iterated. Dimensions past the end of the list are not iterated either
// and have no entry. How a dimension is iterated -- over a declared range, a
// size read while the program runs, or the keys an associative array holds --
// follows from the array's type at that dimension.
//
// Each loop variable is an automatic, read-only variable of the implicit block
// around the loop, declared the way any variable of a block is; this statement
// names which dimension it indexes.
//
// It is one loop however many dimensions it iterates: a `break` in the body
// leaves all of them and a `continue` moves to the next combination of indices
// (LRM 12.8).
struct ForeachStmt {
  ExprId array;
  std::vector<std::optional<ProceduralVarId>> loop_vars;
  StmtId body;

  auto operator==(const ForeachStmt&) const -> bool = default;
};

struct WhileStmt {
  ExprId condition;
  StmtId body;

  auto operator==(const WhileStmt&) const -> bool = default;
};

struct RepeatStmt {
  ExprId count;
  StmtId body;

  auto operator==(const RepeatStmt&) const -> bool = default;
};

struct DoWhileStmt {
  ExprId condition;
  StmtId body;

  auto operator==(const DoWhileStmt&) const -> bool = default;
};

struct ForeverStmt {
  StmtId body;

  auto operator==(const ForeverStmt&) const -> bool = default;
};

struct BreakStmt {
  auto operator==(const BreakStmt&) const -> bool = default;
};

struct ContinueStmt {
  auto operator==(const ContinueStmt&) const -> bool = default;
};

// LRM 13.4.1 `return [expr];`. `value` carries the returned expression for a
// non-void function; it is absent for `return;` and for void functions / tasks.
struct ReturnStmt {
  std::optional<ExprId> value;

  auto operator==(const ReturnStmt&) const -> bool = default;
};

struct TimedStmt {
  TimingControl timing;
  StmtId stmt;

  auto operator==(const TimedStmt&) const -> bool = default;
};

// LRM 9.4.5 `lhs = delay_or_event_control rhs;`: `rhs` is evaluated where the
// statement is reached and its value kept while the procedure waits, and `lhs`
// is evaluated and written once the wait ends (LRM 10.4.1). It is a statement,
// since only a statement stops the procedure. `lhs` is an lvalue as an
// assignment's is.
struct DelayedAssignStmt {
  ExprId lhs;
  DelayOrEventControl control;
  ExprId rhs;

  auto operator==(const DelayedAssignStmt&) const -> bool = default;
};

// LRM 15.5.1 `-> e;` and `->> [ delay_or_event_control ] e;`. The `event`
// ExprId names the event variable. `timing` says when the trigger happens: `->`
// triggers where the statement is reached, and `->>` makes it a nonblocking
// update event due in the NBA region of the slot its control names.
struct EventTriggerStmt {
  ExprId event;
  EffectTiming timing;

  auto operator==(const EventTriggerStmt&) const -> bool = default;
};

// LRM 9.4.3 level-sensitive `wait (cond) body`. `cells` is the storage
// elaboration sealed that `cond` reads, a change to any of which is what can
// make the condition true; what it reaches through a handle, an interface or a
// call is found as each test of it reaches it.
struct WaitStmt {
  ExprId cond;
  StmtId body;
  std::vector<StaticPrefix> cells;

  auto operator==(const WaitStmt&) const -> bool = default;
};

// LRM 15.5.4 `wait_order`: a wait for `events` to be triggered from first to
// last. The process goes on once they have been, or once one is triggered ahead
// of its turn, running the arm the outcome selects first; with no else clause
// the second reaches the tool's own report.
struct WaitOrderStmt {
  std::vector<ExprId> events;
  std::optional<StmtId> pass_stmt;
  std::optional<StmtId> fail_stmt;

  auto operator==(const WaitOrderStmt&) const -> bool = default;
};

// LRM 9.6.1 `wait fork`: block the enclosing process until all of its immediate
// child subprocesses have terminated. Carries no operand -- the child set is
// the executing process's, resolved at runtime.
struct WaitForkStmt {
  auto operator==(const WaitForkStmt&) const -> bool = default;
};

// LRM 9.6.3 `disable fork`: terminate every descendant of the enclosing
// process, including the descendants of subprocesses that have already
// terminated. Like `wait fork` it carries no operand -- the descendant set is
// the executing process's, resolved at runtime -- but it does not block the
// caller.
struct DisableForkStmt {
  auto operator==(const DisableForkStmt&) const -> bool = default;
};

// LRM 9.6.2 `disable <named block or task>`: terminate the activity of the
// named scope so execution resumes at the statement following it. The target is
// selected by static declaration identity, so it may sit in another process and
// in another instance. How the termination is realized -- the scope's runtime
// endpoint, the resumption gate, the unwind -- is synthesized at HIR-to-MIR,
// not carried here.
struct DisableStmt {
  DisableTarget target;

  auto operator==(const DisableStmt&) const -> bool = default;
};

// LRM 10.6 `assign` and `force`: take `target` over with an expression that is
// reevaluated whenever anything it reads changes, which is the continuous
// assignment's own rule applied from a procedural position. `level` is which
// keyword was written, and decides what the takeover outranks. What a takeover
// displaces is never kept, so the two spellings differ in precedence and in
// what they may name, never in what they store.
struct ProceduralContinuousAssignStmt {
  support::TakeoverLevel level;
  ExprId target;
  ExprId source;
  std::vector<StaticPrefix> sensitivity_list;

  auto operator==(const ProceduralContinuousAssignStmt&) const
      -> bool = default;
};

// LRM 10.6 `deassign` and `release`: end the takeover `level` names, handing
// the target to whichever level is still in effect, or to nothing -- in which
// case the target keeps the value it was last given rather than reverting to
// what a displaced write carried.
struct ProceduralContinuousEndStmt {
  support::TakeoverLevel level;
  ExprId target;

  auto operator==(const ProceduralContinuousEndStmt&) const -> bool = default;
};

using StmtData = std::variant<
    EmptyStmt, VarDeclStmt, ExprStmt, BlockStmt, ForkStmt, IfStmt, CaseStmt,
    PatternCaseStmt, RandCaseStmt, AssertStmt, CoverStmt, ConcurrentAssertStmt,
    ConcurrentCoverStmt, ExpectStmt, ForStmt, ForeachStmt, WhileStmt,
    RepeatStmt, DoWhileStmt, ForeverStmt, BreakStmt, ContinueStmt, ReturnStmt,
    TimedStmt, DelayedAssignStmt, EventTriggerStmt, WaitStmt, WaitOrderStmt,
    WaitForkStmt, DisableForkStmt, DisableStmt, ProceduralContinuousAssignStmt,
    ProceduralContinuousEndStmt, ConstraintStmt>;

struct Stmt {
  StmtData data;
  source::SpanId span;

  auto operator==(const Stmt&) const -> bool = default;
};

// The concurrent assertion `data` is, where a procedure reaches one (LRM
// 16.14.6), and nothing for any other statement.
[[nodiscard]] auto ConcurrentAssertionOf(const StmtData& data)
    -> std::optional<ConcurrentAssertion>;

// The assertion `assertion` is, as the assertion control tasks select it and
// as the source names it (LRM 16.14, 20.11).
[[nodiscard]] auto ControlOf(const ConcurrentAssertion& assertion)
    -> ControlledAssertionId;

// The property `assertion` evaluates (LRM 16.12).
[[nodiscard]] auto PropertyOf(const ConcurrentAssertion& assertion)
    -> const PropertySpec&;

}  // namespace lyra::hir

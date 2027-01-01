#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"

#include <algorithm>
#include <cstddef>
#include <expected>
#include <functional>
#include <map>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/access_summary.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/concurrent_assertion.hpp"
#include "lyra/lowering/hir_to_mir/constraint/randomization.hpp"
#include "lyra/lowering/hir_to_mir/covergroup_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/declared_initial_value.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/demanded_body.hpp"
#include "lyra/lowering/hir_to_mir/demanded_reads.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/named_scope.hpp"
#include "lyra/lowering/hir_to_mir/only_accesses_storage.hpp"
#include "lyra/lowering/hir_to_mir/passing.hpp"
#include "lyra/lowering/hir_to_mir/process_code.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/assertions.hpp"
#include "lyra/lowering/hir_to_mir/statement/assignment.hpp"
#include "lyra/lowering/hir_to_mir/statement/blocks.hpp"
#include "lyra/lowering/hir_to_mir/statement/branches.hpp"
#include "lyra/lowering/hir_to_mir/statement/disable.hpp"
#include "lyra/lowering/hir_to_mir/statement/flow.hpp"
#include "lyra/lowering/hir_to_mir/statement/foreach.hpp"
#include "lyra/lowering/hir_to_mir/statement/fork_join.hpp"
#include "lyra/lowering/hir_to_mir/statement/loops.hpp"
#include "lyra/lowering/hir_to_mir/statement/procedural_continuous.hpp"
#include "lyra/lowering/hir_to_mir/statement/timing.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/process_hints.hpp"
#include "lyra/support/read_set.hpp"
#include "lyra/support/waits_on_every_input.hpp"

namespace lyra::lowering::hir_to_mir {

using support::WaitsOnEveryInput;

namespace {

// Whether `stmt`, a statement of `body`, forks or schedules something to happen
// after the call running it has returned: a fork, a nonblocking assignment
// (LRM 10.4.2) or event trigger, a deferred assertion.
auto OutlivesItsCall(const hir::ProceduralBody& body, const hir::Stmt& stmt)
    -> bool {
  const auto nonblocking = [](const hir::EffectTiming& timing) {
    return std::visit(
        Overloaded{
            [](const hir::ImmediateEffect&) { return false; },
            [](const hir::NonBlockingEffect&) { return true; }},
        timing);
  };
  // A deferred assertion holds its action for a later region (LRM 16.4).
  const auto deferred = [](hir::AssertionTiming timing) {
    switch (timing) {
      case hir::AssertionTiming::kSimple:
        return false;
      case hir::AssertionTiming::kObserved:
      case hir::AssertionTiming::kFinal:
        return true;
    }
    throw InternalError("OutlivesItsCall: unknown assertion timing");
  };
  return std::visit(
      Overloaded{
          [](const hir::EmptyStmt&) { return false; },
          [](const hir::VarDeclStmt&) { return false; },
          [&](const hir::ExprStmt& s) {
            const auto* assign =
                std::get_if<hir::AssignExpr>(&body.code.exprs.Get(s.expr).data);
            return assign != nullptr && nonblocking(assign->timing);
          },
          [](const hir::BlockStmt&) { return false; },
          [](const hir::ForkStmt&) { return true; },
          [](const hir::IfStmt&) { return false; },
          [](const hir::CaseStmt&) { return false; },
          [](const hir::PatternCaseStmt&) { return false; },
          [](const hir::RandCaseStmt&) { return false; },
          [&](const hir::AssertStmt& s) { return deferred(s.timing); },
          [&](const hir::CoverStmt& s) { return deferred(s.timing); },
          [](const hir::ConcurrentAssertStmt&) { return false; },
          [](const hir::ConcurrentCoverStmt&) { return false; },
          [](const hir::ExpectStmt&) { return false; },
          [](const hir::ForStmt&) { return false; },
          [](const hir::ForeachStmt&) { return false; },
          [](const hir::WhileStmt&) { return false; },
          [](const hir::RepeatStmt&) { return false; },
          [](const hir::DoWhileStmt&) { return false; },
          [](const hir::ForeverStmt&) { return false; },
          [](const hir::BreakStmt&) { return false; },
          [](const hir::ContinueStmt&) { return false; },
          [](const hir::ReturnStmt&) { return false; },
          [](const hir::TimedStmt&) { return false; },
          [](const hir::DelayedAssignStmt&) { return false; },
          [&](const hir::EventTriggerStmt& s) { return nonblocking(s.timing); },
          [](const hir::WaitStmt&) { return false; },
          [](const hir::WaitOrderStmt&) { return false; },
          [](const hir::WaitForkStmt&) { return false; },
          [](const hir::DisableForkStmt&) { return false; },
          [](const hir::DisableStmt&) { return false; },
          [](const hir::ProceduralContinuousAssignStmt&) { return false; },
          [](const hir::ProceduralContinuousEndStmt&) { return false; },
          [](const hir::ConstraintStmt&) { return false; }},
      stmt.data);
}

}  // namespace

auto ProcessLowerer::LowerStmt(const hir::Stmt& stmt, WalkFrame frame)
    -> diag::Result<mir::Stmt> {
  const diag::FailureContext at(stmt.span);
  frame = frame.WithSpan(stmt.span);
  // A constant function schedules nothing to happen after it returns (LRM
  // 13.4.3), and the front end refuses a constant function call that reaches
  // such a statement, so the form one runs leaves it out rather than keep the
  // call's own variables past the call.
  if (frame.IsImmediateFunctionContext() && OutlivesItsCall(*hir_body_, stmt)) {
    return mir::Stmt{.data = mir::EmptyStmt{}};
  }
  if (demanded_ != nullptr) {
    return mir::LoweredFrom(demanded_->LowerStmt(stmt, frame), stmt.span);
  }
  diag::Result<mir::Stmt> lowered = std::visit(
      Overloaded{
          [&](const hir::EmptyStmt&) { return LowerEmptyStmt(); },
          [&](const hir::VarDeclStmt& v) {
            return LowerVarDeclStmt(*this, frame, v);
          },
          [&](const hir::ExprStmt& e) {
            return LowerExprStmt(*this, frame, e);
          },
          [&](const hir::BlockStmt& b) {
            return LowerBlockStmt(*this, frame, b);
          },
          [&](const hir::ForkStmt& f) {
            return LowerForkStmt(*this, frame, f);
          },
          [&](const hir::IfStmt& i) { return LowerIfStmt(*this, frame, i); },
          [&](const hir::CaseStmt& c) {
            return LowerCaseStmt(*this, frame, c);
          },
          [&](const hir::PatternCaseStmt& c) {
            return LowerPatternCaseStmt(*this, frame, c);
          },
          [&](const hir::RandCaseStmt& r) {
            return LowerRandCaseStmt(*this, frame, r);
          },
          [&](const hir::AssertStmt& a) {
            return LowerAssertStmt(*this, frame, a);
          },
          [&](const hir::CoverStmt& c) {
            return LowerCoverStmt(*this, frame, c);
          },
          [&](const hir::ConcurrentAssertStmt& a) {
            return LowerProceduralConcurrentAssertionStmt(
                *this, frame, hir::ConcurrentAssertion{a});
          },
          [&](const hir::ConcurrentCoverStmt& c) {
            return LowerProceduralConcurrentAssertionStmt(
                *this, frame, hir::ConcurrentAssertion{c});
          },
          [&](const hir::ExpectStmt& e) {
            return LowerExpectStmt(*this, frame, e, stmt.span);
          },
          [&](const hir::ForStmt& f) { return LowerForStmt(*this, frame, f); },
          [&](const hir::ForeachStmt& f) {
            return LowerForeachStmt(*this, frame, f);
          },
          [&](const hir::WhileStmt& w) {
            return LowerWhileStmt(*this, frame, w);
          },
          [&](const hir::RepeatStmt& r) {
            return LowerRepeatStmt(*this, frame, r);
          },
          [&](const hir::DoWhileStmt& d) {
            return LowerDoWhileStmt(*this, frame, d);
          },
          [&](const hir::ForeverStmt& f) {
            return LowerForeverStmt(*this, frame, f);
          },
          [&](const hir::BreakStmt&) { return LowerBreakStmt(frame); },
          [&](const hir::ContinueStmt&) { return LowerContinueStmt(frame); },
          [&](const hir::ReturnStmt& r) {
            return LowerReturnStmt(*this, frame, r);
          },
          [&](const hir::TimedStmt& t) {
            return LowerTimedStmt(*this, frame, t);
          },
          [&](const hir::DelayedAssignStmt& a) {
            return LowerDelayedAssignStmt(*this, frame, a);
          },
          [&](const hir::EventTriggerStmt& et) {
            return LowerEventTriggerStmt(*this, frame, et);
          },
          [&](const hir::WaitStmt& w) {
            return LowerWaitStmt(*this, frame, w);
          },
          [&](const hir::WaitOrderStmt& w) {
            return LowerWaitOrderStmt(*this, frame, w);
          },
          [&](const hir::WaitForkStmt&) {
            return LowerWaitForkStmt(*this, frame);
          },
          [&](const hir::DisableForkStmt&) {
            return LowerDisableForkStmt(*this, frame);
          },
          [&](const hir::DisableStmt& d) {
            return LowerDisableStmt(*this, frame, d);
          },
          [&](const hir::ProceduralContinuousAssignStmt& pca) {
            return LowerProceduralContinuousAssignStmt(*this, frame, pca);
          },
          [&](const hir::ProceduralContinuousEndStmt& pce) {
            return LowerProceduralContinuousEndStmt(*this, frame, pce);
          },
          [&](const hir::ConstraintStmt& c) {
            return LowerConstraintStmt(*this, frame, c);
          },
      },
      stmt.data);
  return mir::LoweredFrom(std::move(lowered), stmt.span);
}

namespace {

auto LowerStraightLineBodyInto(ProcessLowerer& process, WalkFrame frame)
    -> diag::Result<void> {
  frame = frame.WithSourceStatements();
  const hir::ProceduralBody& body = process.HirBody();
  const hir::Stmt& root = body.stmts.Get(process.HirRootStmt());
  // A body whose root statement is the block of its own scope begins and ends
  // as that block does.
  const auto* block = std::get_if<hir::BlockStmt>(&root.data);
  if (block != nullptr && block->scope == body.root_scope) {
    auto lowered = process.LowerStmt(root, frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    frame.Builder().AppendStmt(*std::move(lowered));
    return {};
  }
  // Any other body is its scope's one statement, so what a covergroup samples
  // at the scope (LRM 19.3) is triggered around it here, its end on every
  // normal way out.
  const ScopeBlockEvents& events =
      process.Scopes().Get(body.root_scope).block_events;
  const WalkFrame around_root = frame.WithSpan(root.span);
  AppendBlockEventTriggers(process, around_root, events.at_begin);
  const NormalCleanup end{
      .emit =
          [&](const WalkFrame& at) {
            AppendBlockEventTriggers(process, at, events.at_end);
          },
      .outer = frame.normal_cleanups};
  auto lowered = process.LowerStmt(
      root, events.at_end.empty() ? frame : frame.WithNormalCleanup(end));
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  frame.Builder().AppendStmt(*std::move(lowered));
  end.emit(around_root);
  return {};
}

// What the way a procedure that runs its statement once is executed decides of
// its body. One that runs as a function call returns once its statement ends;
// any other is the coroutine a thread runs.
struct BodyOfExecution {
  bool runs_as_function_call = false;
};

auto LowerStraightLineProcedure(
    ProcessLowerer& process, source::SpanId declared_at,
    const BodyOfExecution& body) -> diag::Result<mir::CallableCode> {
  const WalkFrame& parent = process.OwnerCtorFrame();
  mir::CallableCode code = mir::CallableCode::Defined(declared_at);
  CallableBindings bindings(process.Owner().Unit(), code);
  const mir::LocalId self_id = bindings.Declare(
      ReceiverOrigin{}, parent.current_class.cls->self_pointer_type);
  code.params = {self_id};
  const WalkFrame entry_frame =
      process
          .InRootScope(parent.WithBlock(&code.Body()).WithBindings(&bindings))
          .WithRunsAsFunctionCall(body.runs_as_function_call)
          .WithMayRunBeforeActivation(false);
  const WalkFrame body_frame =
      body.runs_as_function_call
          ? BeginActivationOf(process, entry_frame, process.HirRootStmt())
          : entry_frame.WithActivation(ActivationOfInstance{});
  auto lowered = LowerStraightLineBodyInto(process, body_frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  // A procedure completes by falling off its end, which is a real body
  // statement rather than an implicit exit (LRM 9.2). A process's coroutine
  // result type is what makes that return a coroutine completion.
  body_frame.Builder().AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  const auto& builtins = process.Owner().Unit().builtins;
  code.result_type =
      body.runs_as_function_call ? builtins.void_type : builtins.coroutine_void;
  return code;
}

// The member of the object a static process runs on that a `disable` finds the
// process by, none where it enters nothing one can name (LRM 9.6.2).
auto ActivationMember(const ProcessLowerer& process)
    -> std::optional<mir::ClassFieldTarget> {
  return process.ProcessActivation().transform(InstanceFieldOf);
}

// What follows a forever process's body each time round, appended to the
// body's block.
using AfterBody = std::function<void(mir::Builder)>;

// Wraps the body of the process declared at `declared_at` in a `forever`
// loop. `ahead` adds what the process does once, before the loop, to the block
// the frame it is handed is writing, and answers what follows the body each
// time round.
template <typename Ahead>
auto LowerForeverProcess(
    ProcessLowerer& process, source::SpanId declared_at, Ahead ahead)
    -> diag::Result<mir::CallableCode> {
  const WalkFrame& parent = process.OwnerCtorFrame();
  mir::CallableCode code = mir::CallableCode::Defined(declared_at);
  CallableBindings bindings(process.Owner().Unit(), code);
  const mir::LocalId self_id = bindings.Declare(
      ReceiverOrigin{}, parent.current_class.cls->self_pointer_type);
  code.params = {self_id};
  const WalkFrame entry_frame =
      process
          .InRootScope(parent.WithBlock(&code.Body()).WithBindings(&bindings))
          .WithActivation(ActivationOfInstance{});
  diag::Result<AfterBody> after_body = ahead(entry_frame);
  if (!after_body) return std::unexpected(std::move(after_body.error()));
  mir::Block body_block;
  {
    const WalkFrame body_frame =
        entry_frame.WithLoopPreheader(&code.Body()).WithBlock(&body_block);
    auto lowered = LowerStraightLineBodyInto(process, body_frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    (*after_body)(body_frame.Builder());
  }

  mir::Builder entry = entry_frame.Builder();
  const mir::BlockId body_scope_id = entry.AddScope(std::move(body_block));
  entry.AppendStmt(
      mir::ForStmt{
          .init = {},
          .condition = std::nullopt,
          .step = {},
          .scope = body_scope_id});
  entry.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  code.result_type = process.Owner().Unit().builtins.coroutine_void;
  return code;
}

// An `always` / `always_ff`: the body carries whatever timing it has, so
// nothing follows it.
auto LowerAlwaysProcess(ProcessLowerer& process, source::SpanId declared_at)
    -> diag::Result<mir::CallableCode> {
  return LowerForeverProcess(
      process, declared_at, [](const WalkFrame&) -> diag::Result<AfterBody> {
        return AfterBody{[](mir::Builder) {}};
      });
}

// The record of what a process accesses, `summary` saying what that is, read
// on the object of the scope the process belongs to. It is the same for every
// instance of the scope, so the unit states it once, as a constant.
auto ProcessSummary(
    const ProcessLowerer& process, const hir::AccessSummary& summary,
    bool only_accesses_storage) -> diag::Result<mir::ConstantId> {
  auto record = process.SummaryOf(
      summary, CallableForm::kInstanceMember, only_accesses_storage);
  if (!record) return std::unexpected(std::move(record.error()));
  return InternSummary(process.Owner().Unit(), *std::move(record));
}

// Whether the unit states `hint` of each process, which the run is told before
// the process runs.
auto States(const ProcessLowerer& process, support::ProcessHint hint) -> bool {
  return process.Owner().ProcessHints().States(hint);
}

// Whether the process runs `summary`'s body once each time an event control it
// waits at the head of its text is triggered (LRM 9.4.2), and running it does
// nothing but read storage and schedule updates of it. What the process
// scheduled last is then what it would schedule again for as long as nothing
// acts on that storage, which is worth telling the run.
auto OnlyReadsAndSchedules(
    const ProcessLowerer& process, const hir::AccessSummary& summary) -> bool {
  const auto* timed = std::get_if<hir::TimedStmt>(
      &process.HirBody().stmts.Get(process.HirRootStmt()).data);
  return timed != nullptr &&
         std::holds_alternative<hir::EventControl>(timed->timing) &&
         std::ranges::none_of(summary.writes, LandsAsTheBodyRuns) &&
         OnlyAccessesStorage(process, summary, timed->stmt);
}

// The record that tells the run, ahead of a process running, what the process
// writes as it runs, `summary` saying what it accesses; none where the unit
// states no process's writes.
auto WritesToldAhead(
    const ProcessLowerer& process, const hir::AccessSummary& summary)
    -> diag::Result<std::optional<mir::ConstantId>> {
  if (!States(process, support::ProcessHint::kWrites)) return std::nullopt;
  return ProcessSummary(process, WritesAsTheBodyRuns(summary), false)
      .transform([](mir::ConstantId record) { return std::optional{record}; });
}

// The same for an `always` / `always_ff`, which tells everything the process
// accesses where the run can act on it. Any other tells its writes alone, since
// a record is built into every program.
auto AccessesToldAhead(
    const ProcessLowerer& process, const hir::AccessSummary& summary)
    -> diag::Result<std::optional<mir::ConstantId>> {
  if (!States(process, support::ProcessHint::kReads) ||
      !OnlyReadsAndSchedules(process, summary)) {
    return WritesToldAhead(process, summary);
  }
  return ProcessSummary(process, summary, true)
      .transform([](mir::ConstantId record) { return std::optional{record}; });
}

// What an `always_comb` / `always_latch` waits for, numbered as the record of
// what it accesses numbers them: the reads a change of which is told, in order.
// One the run finds a change of by comparing is waited for whatever is
// demanded, so it is a read of no number.
auto ReadsOfImplicitList(const hir::AccessSummary& summary)
    -> std::vector<ListedRead> {
  std::vector<ListedRead> listed;
  listed.reserve(summary.reads.size());
  std::size_t told = 0;
  for (const hir::StaticPrefix& read : summary.reads) {
    const bool numbered = hir::PositionsOf(read.part).change_told;
    listed.push_back(
        ListedRead{
            .cell = read.cell,
            .read = numbered ? support::ReadSet::Of(told++)
                             : support::ReadSet::None(),
            .whole = numbered && hir::MayBeWhole(read.part)});
  }
  return listed;
}

// Whether `change` waits for any change of one variable, or of one part of it,
// that its expression names and does nothing more with. A change of what an
// operator makes of a variable is fewer changes than the variable has.
auto IsOfWhatItNames(
    const ProcessLowerer& process, const hir::ValueChange& change) -> bool {
  if (change.edge != support::EventEdge::kAnyChange ||
      change.cells.size() != 1) {
    return false;
  }
  const auto* select =
      std::get_if<hir::PrefixSelect>(&change.cells.front().part);
  return select != nullptr
             ? select->prefix == change.signal
             : CellNamedWhole(process.HirExprs().Get(change.signal))
                   .has_value();
}

// What the event control or implicit list `timing` waits for, in its order, or
// why there is no such list: a control of another kind has none, and where an
// entry waits for less than any change of what it names -- an edge, a
// condition, a trigger of an event, a value worked out -- which changes run the
// statement after it decides what that leaves behind.
auto ReadsOfList(
    const ProcessLowerer& process, const hir::TimingControl& timing)
    -> std::expected<std::vector<ListedRead>, WaitsOnEveryInput> {
  if (const auto* implicit = std::get_if<hir::ImplicitEventControl>(&timing)) {
    return NumberedInOrder(implicit->sensitivity_list);
  }
  const auto* control = std::get_if<hir::EventControl>(&timing);
  if (control == nullptr) {
    return std::unexpected(WaitsOnEveryInput::kHasNoSingleList);
  }
  std::vector<hir::StaticPrefix> cells;
  for (const hir::EventEntry& entry : control->entries) {
    const auto* change = std::get_if<hir::ValueChange>(&entry.occurrence);
    if (change == nullptr || !IsOfWhatItNames(process, *change) ||
        entry.condition.has_value()) {
      return std::unexpected(WaitsOnEveryInput::kWaitsForOccurrences);
    }
    cells.insert(cells.end(), change->cells.begin(), change->cells.end());
  }
  return NumberedInOrder(cells);
}

// The function saying what the result of an `always` / `always_ff` rests on,
// where its text is a wait on a list and then what it does each time.
auto DemandedOfTimedAlways(
    const ProcessLowerer& process, const hir::AccessSummary& summary)
    -> diag::Result<DemandedCode> {
  const auto* timed = std::get_if<hir::TimedStmt>(
      &process.HirBody().stmts.Get(process.HirRootStmt()).data);
  if (timed == nullptr) {
    return DemandedCode(std::unexpect, WaitsOnEveryInput::kHasNoSingleList);
  }
  std::expected<std::vector<ListedRead>, WaitsOnEveryInput> listed =
      ReadsOfList(process, timed->timing);
  if (!listed.has_value()) {
    return DemandedCode(std::unexpect, listed.error());
  }
  return process.DemandedOf(*std::move(listed), summary, timed->stmt);
}

// An `always_comb` / `always_latch` (LRM 9.2.2.2.1): its list is collected
// once, ahead of the loop, from the record of what it accesses, and waited on
// after the body each time round.
auto LowerImplicitListProcess(
    ProcessLowerer& process, source::SpanId declared_at,
    const hir::AccessSummary& summary) -> diag::Result<ProcessCode> {
  auto record = ProcessSummary(process, summary, false);
  if (!record) return std::unexpected(std::move(record.error()));
  auto demanded = process.DemandedOf(
      ReadsOfImplicitList(summary), summary, process.HirRootStmt());
  if (!demanded) return std::unexpected(std::move(demanded.error()));
  auto body = LowerForeverProcess(
      process, declared_at,
      [&](const WalkFrame& entry_frame) -> diag::Result<AfterBody> {
        const HeldWait held = HoldImplicitList(entry_frame, process, *record);
        return AfterBody{[&process, held](mir::Builder body) {
          body.AppendStmt(BuildParkStmt(process.Owner(), body, held));
        }};
      });
  if (!body) return std::unexpected(std::move(body.error()));
  return ProcessCode{
      .body = *std::move(body),
      .summary = States(process, support::ProcessHint::kWrites)
                     ? std::optional{*record}
                     : std::nullopt,
      .demanded = *std::move(demanded),
      .activation = ActivationMember(process)};
}

// An `always` / `always_ff`, `summary` saying what it accesses as it runs.
auto LowerTimedAlwaysProcess(
    ProcessLowerer& process, source::SpanId declared_at,
    const hir::AccessSummary& summary) -> diag::Result<ProcessCode> {
  auto told = AccessesToldAhead(process, summary);
  if (!told) return std::unexpected(std::move(told.error()));
  auto demanded = DemandedOfTimedAlways(process, summary);
  if (!demanded) return std::unexpected(std::move(demanded.error()));
  auto body = LowerAlwaysProcess(process, declared_at);
  if (!body) return std::unexpected(std::move(body.error()));
  return ProcessCode{
      .body = *std::move(body),
      .summary = *told,
      .demanded = *std::move(demanded),
      .activation = ActivationMember(process)};
}

// A formal each activation makes for itself (LRM 13.3.2) that brings a value
// in: the parameter the call hands it through, which the variable starts at.
// Where the variable is held as the value itself it is the parameter.
auto DeclareParameterVar(
    ProcessLowerer& process, const WalkFrame& frame, hir::ProceduralVarId var,
    const hir::ProceduralVarDecl& decl) -> mir::LocalId {
  const mir::TypeId value_type = process.Owner().TranslateType(decl.type);
  if (!decl.observed && !decl.lifetime_extended) {
    const mir::LocalId parameter = frame.bindings->DeclareProcedural(
        ProceduralOrigin{.var = var}, decl.name, value_type);
    process.MapProceduralVar(var, AutomaticVarBinding{.type = value_type});
    return parameter;
  }
  mir::Builder body = frame.Builder();
  const mir::LocalId parameter = frame.bindings->DeclareAnonymous(value_type);
  body.AppendStmt(LowerVarStart(process, frame, var, decl.name, [&] {
    return body.ReadLocal(parameter, value_type);
  }));
  return parameter;
}

// The variables a subroutine's scope declares before its first statement: the
// formals and, for a non-void function, the result (LRM 13.4.1) that are
// variables of its body.
auto DeclaredAhead(const hir::SubroutineDecl& decl)
    -> std::vector<hir::ProceduralVarId> {
  std::vector<hir::ProceduralVarId> declared;
  declared.reserve(decl.params.size() + 1);
  const auto declare = [&](const hir::SubroutineVariable& variable) {
    std::visit(
        Overloaded{
            [&](hir::ProceduralVarId var) { declared.push_back(var); },
            [](const hir::RoutedValueRef&) {},
            [](const hir::NamespaceValueRef&) {}},
        variable);
  };
  for (const auto& param : decl.params) declare(param.variable);
  if (decl.result_var.has_value()) declare(*decl.result_var);
  return declared;
}

// Whether a subroutine's body runs as a function call, which a function's and
// a constraint block's do and a task's does not (LRM 13.4, 18.5).
auto RunsAsFunctionCall(hir::SubroutineKind kind) -> bool {
  switch (kind) {
    case hir::SubroutineKind::kTask:
      return false;
    case hir::SubroutineKind::kFunction:
    case hir::SubroutineKind::kConstraintBlock:
    case hir::SubroutineKind::kStaticConstraintBlock:
      return true;
  }
  throw InternalError("RunsAsFunctionCall: unknown SubroutineKind");
}

}  // namespace

auto ProcessLowerer::Run(const hir::Process& src) -> diag::Result<ProcessCode> {
  const diag::FailureContext at(src.span);
  return std::visit(
      Overloaded{
          // An initial procedure is a process of its own (LRM 9.5), and its
          // body is the coroutine a thread runs.
          [&](const hir::InitialProcess& initial) -> diag::Result<ProcessCode> {
            auto told = WritesToldAhead(*this, initial.summary);
            if (!told) return std::unexpected(std::move(told.error()));
            auto body = LowerStraightLineProcedure(
                *this, src.span,
                BodyOfExecution{.runs_as_function_call = false});
            if (!body) return std::unexpected(std::move(body.error()));
            return ProcessCode{
                .body = *std::move(body),
                .summary = *told,
                .demanded =
                    std::unexpected(WaitsOnEveryInput::kHasNoSingleList),
                .activation = ActivationMember(*this)};
          },
          // The final procedures are function calls one process makes in turn
          // (LRM 9.2.3), which the run is told nothing of ahead.
          [&](const hir::FinalProcess&) -> diag::Result<ProcessCode> {
            auto body = LowerStraightLineProcedure(
                *this, src.span,
                BodyOfExecution{.runs_as_function_call = true});
            if (!body) return std::unexpected(std::move(body.error()));
            return ProcessCode{
                .body = *std::move(body),
                .summary = std::nullopt,
                .demanded =
                    std::unexpected(WaitsOnEveryInput::kHasNoSingleList),
                .activation = std::nullopt};
          },
          [&](const hir::AlwaysProcess& always) {
            return LowerTimedAlwaysProcess(*this, src.span, always.summary);
          },
          [&](const hir::AlwaysFfProcess& always_ff) {
            return LowerTimedAlwaysProcess(*this, src.span, always_ff.summary);
          },
          [&](const hir::AlwaysCombProcess& comb) {
            return LowerImplicitListProcess(*this, src.span, comb.summary);
          },
          [&](const hir::AlwaysLatchProcess& latch) {
            return LowerImplicitListProcess(*this, src.span, latch.summary);
          }},
      src.kind);
}

auto ProcessLowerer::EnterSubroutineBody(
    const hir::SubroutineDecl& src, std::optional<CallableForm> member_form,
    mir::CallableCode& code, CallableBindings& bindings)
    -> BoundImplicitParameters {
  const WalkFrame& parent = owner_ctor_frame_;
  // A task or function is a scope the source named (LRM 23.9), so the body
  // starts inside it and `%m` there reports the task, not the scope around
  // it. What it takes ahead of its formals is what the class declaring it
  // states; a subroutine of a namespace unit (LRM 26.3) is a member of no
  // class and takes nothing.
  const WalkFrame entry_frame =
      InRootScope(parent.WithBlock(&code.Body()).WithBindings(&bindings))
          .WithRunsAsFunctionCall(RunsAsFunctionCall(src.kind));
  if (!member_form.has_value()) {
    return BoundImplicitParameters{
        .params = {}, .runs_on = std::nullopt, .frame = entry_frame};
  }
  return BindImplicitParameters(
      Owner(), entry_frame, Owner().GetClassShape(parent.current_class.id),
      *member_form);
}

auto ProcessLowerer::SummaryOf(
    const hir::AccessSummary& summary, std::optional<CallableForm> form,
    bool only_accesses_storage) const -> diag::Result<mir::ConstantValue> {
  const WalkFrame& parent = owner_ctor_frame_;
  AccessSummaryBuilder record(
      Owner(), HasEnclosingScope() ? &EnclosingScopeLowerer() : nullptr,
      InRootScope(parent), [&](const WalkFrame& frame, mir::ExprId on) {
        if (!form.has_value()) {
          return BoundImplicitParameters{
              .params = {}, .runs_on = std::nullopt, .frame = frame};
        }
        return RestoreImplicitParameters(
            Owner(), frame, Owner().GetClassShape(parent.current_class.id),
            *form, on);
      });
  // Read as the body's text is, by a lowering of its own, so what it binds
  // along the way stays with the record.
  ProcessLowerer reading = *this;
  if (auto stated = StateSummary(reading, record, summary); !stated) {
    return std::unexpected(std::move(stated.error()));
  }
  if (only_accesses_storage) record.SetOnlyAccessesStorage();
  return std::move(record).Build();
}

auto ProcessLowerer::DemandedOf(
    std::vector<ListedRead> listed, const hir::AccessSummary& summary,
    hir::StmtId from) const -> diag::Result<DemandedCode> {
  const auto none = [](WaitsOnEveryInput why) -> DemandedCode {
    return std::unexpected(why);
  };
  if (!States(*this, support::ProcessHint::kWrites) ||
      !States(*this, support::ProcessHint::kDemanded)) {
    return none(WaitsOnEveryInput::kNotStated);
  }
  // A function of the source is not asked what its own result rests on.
  if (!summary.calls.empty()) return none(WaitsOnEveryInput::kCallsAFunction);
  if (!std::ranges::all_of(summary.writes, LandsAsTheBodyRuns)) {
    return none(WaitsOnEveryInput::kAssignsLater);
  }
  // A `disable` can end a body inside a scope it can name (LRM 9.6.2).
  if (EntersNamedScope(from)) return none(WaitsOnEveryInput::kHoldsANamedBlock);
  if (!OnlyAccessesStorage(*this, summary, from)) {
    return none(WaitsOnEveryInput::kMayDoMoreThanAssign);
  }
  ProcessLowerer reading = *this;
  std::expected<DemandedBody, WaitsOnEveryInput> body =
      DemandedBody::Of(reading, std::move(listed), summary, from);
  if (!body.has_value()) return none(body.error());
  reading.demanded_ = &*body;
  return BuildDemandedCode(
             Owner(),
             InRootScope(owner_ctor_frame_)
                 .WithSpan(hir_body_->stmts.Get(from).span),
             [&](const WalkFrame& frame, mir::LocalId answer) {
               return body->Append(frame, answer);
             })
      .transform(
          [](mir::CallableCode code) { return DemandedCode(std::move(code)); });
}

auto ProcessLowerer::DeclareReferenceFormal(
    CallableBindings& bindings, hir::ProceduralVarId var,
    const hir::ProceduralVarDecl& declared, mir::TypeId type) -> mir::LocalId {
  const mir::LocalId parameter = bindings.DeclareProcedural(
      ProceduralOrigin{.var = var}, declared.name, type);
  MapProceduralVar(var, AutomaticVarBinding{.type = type});
  return parameter;
}

template <typename AfterFormals>
auto ProcessLowerer::LowerSubroutine(
    const hir::SubroutineDecl& src, std::optional<CallableForm> member_form,
    std::span<const SubroutineStatic> made_anew, AfterFormals after_formals)
    -> diag::Result<mir::CallableCode> {
  mir::CallableCode code = mir::CallableCode::Defined(src.span);
  CallableBindings bindings(Owner().Unit(), code);
  BoundImplicitParameters bound =
      EnterSubroutineBody(src, member_form, code, bindings);
  WalkFrame body_frame = bound.frame;
  std::vector<mir::LocalId> params = std::move(bound.params);
  runs_on_ = bound.runs_on;
  const mir::CompilationUnit& unit = Owner().Unit();

  // A formal or the result a detached branch names lives in a cell the body's
  // entry makes, kept alive by every branch naming it (LRM 6.21); it starts
  // where the others do, and the completion reads it from that cell.
  OpenActivationScope(*this, body_frame, DeclaredAhead(src));

  // A variable the subroutine keeps for every call that this body makes anew
  // starts at its type's value, before anything the call hands in is written
  // into it (LRM 13.4.3); a reference to it then names this one.
  for (const SubroutineStatic& kept : made_anew) {
    body_frame.Builder().AppendStmt(
        mir::LocalDeclStmt{
            .target = bindings.DeclareNamed(
                kept.origin, kept.name, Owner().TranslateType(kept.type)),
            .init = BuildDeclaredInitialValue(Owner(), body_frame, kept.type)});
  }

  // Formals normalize into the signature's data flow (LRM 13.5). A formal that
  // brings a value in is a parameter; one that is no parameter brings nothing
  // in, and its variable's final value rides the completion payload -- copied
  // out at completion rather than aliased live. An `inout` is both a parameter
  // and a payload component.
  for (const auto& param : src.params) {
    const mir::TypeId value_type = Owner().TranslateType(param.type);
    const std::optional<mir::TypeId> param_type =
        ParamTypeOf(Owner().Unit(), value_type, param.direction);
    const bool by_reference =
        param_type.has_value() && unit.types.Get(*param_type).Borrows();

    // A variable every call shares (LRM 13.3.2) is assigned what the call hands
    // in as the body begins; an output there takes nothing in and keeps what
    // the last call left.
    const auto shared = [&] -> std::optional<mir::LocalId> {
      if (!param_type.has_value()) return std::nullopt;
      if (by_reference) {
        throw InternalError(
            "ProcessLowerer::LowerSubroutine: a formal bound by reference is "
            "one every call shares, though it stands for the actual each call "
            "binds (LRM 13.5.2) -- please report this as a bug");
      }
      mir::Builder body = body_frame.Builder();
      const mir::LocalId parameter = bindings.DeclareAnonymous(value_type);
      const AccessPath place{
          .owner = body.Add(
              LowerSubroutineVariableExpr(*this, body_frame, param.variable)),
          .descent = {}};
      body.AppendStmt(
          mir::ExprStmt{
              .expr = body.Add(BuildStoreExpr(
                  Owner().Unit(), body, place,
                  body.ReadLocal(parameter, value_type)))});
      return parameter;
    };
    // A variable this activation makes starts at what the call hands in, or
    // at its default where the call hands in nothing.
    const auto of_this_activation =
        [&](hir::ProceduralVarId var,
            const hir::ProceduralVarDecl& decl) -> std::optional<mir::LocalId> {
      if (!param_type.has_value()) {
        body_frame.Builder().AppendStmt(LowerVarStart(
            *this, body_frame, var, decl.name,
            DefaultInitialValue(*this, body_frame, decl)));
        return std::nullopt;
      }
      if (by_reference) {
        return DeclareReferenceFormal(bindings, var, decl, *param_type);
      }
      return DeclareParameterVar(*this, body_frame, var, decl);
    };

    const std::optional<mir::LocalId> parameter = std::visit(
        Overloaded{
            [&](hir::ProceduralVarId var) -> std::optional<mir::LocalId> {
              return of_this_activation(
                  var, src.body.code.procedural_vars.Get(var));
            },
            [&](const hir::RoutedValueRef&) { return shared(); },
            [&](const hir::NamespaceValueRef&) { return shared(); }},
        param.variable);
    if (parameter.has_value()) params.push_back(*parameter);
    switch (param.direction) {
      case hir::ParamDirection::kOutput:
      case hir::ParamDirection::kInOut:
        output_vars_.push_back(param.variable);
        break;
      case hir::ParamDirection::kInput:
      case hir::ParamDirection::kRef:
      case hir::ParamDirection::kConstRef:
        break;
    }
  }

  // LRM 13.4.1 implicit result variable: the leading completion-payload
  // component, the value a fall-through or value-less `return` carries. One the
  // body declares starts at its default on each call (declared without its
  // source name, which is the function's own and has to keep resolving to the
  // function for a self-recursive call); one every call shares (LRM 13.3.2)
  // keeps what the last call left. void functions and tasks have none.
  if (src.result_var.has_value()) {
    std::visit(
        Overloaded{
            [&](hir::ProceduralVarId var) {
              body_frame.Builder().AppendStmt(LowerVarStart(
                  *this, body_frame, var, std::nullopt,
                  DefaultInitialValue(
                      *this, body_frame,
                      src.body.code.procedural_vars.Get(var))));
            },
            [](const hir::RoutedValueRef&) {},
            [](const hir::NamespaceValueRef&) {}},
        *src.result_var);
    result_var_ = src.result_var;
  }

  // A definition produces the completion its declaration fixes, so it reads
  // that interface from the declaration rather than assembling it from the
  // locals it just built.
  const mir::TypeId result_type = SubroutineCallTypeOf(Owner(), src);
  result_type_ = result_type;
  result_passing_ = ResultPassingOf(src.result_direction);
  declared_result_type_ = src.result_type;

  auto after = after_formals(code, bindings, body_frame, params);
  if (!after) return std::unexpected(std::move(after.error()));

  DeclareCallerLocation(
      Owner().Unit(), src.track_caller, bindings, code, params);

  // Any task can be named by a `disable` (LRM 9.6.2), so the whole body is one
  // scope each activation of it stands inside: one that is disabled leaves
  // through its own body end and completes normally there, so the enabling
  // statement resumes and the completion payload is still produced, the LRM
  // leaving a disabled task's output values unspecified. No `disable` names a
  // function.
  if (Owner().Unit().types.Get(result_type).Is<mir::CoroutineType>()) {
    const WalkFrame task_frame = BeginActivation(*this, body_frame);
    auto lowered = BuildScope(
        *this, task_frame, hir_body_->root_scope,
        [&](const WalkFrame& inside) -> diag::Result<void> {
          return body_writer_ ? body_writer_(*this, inside)
                              : LowerStraightLineBodyInto(*this, inside);
        });
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    task_frame.Builder().AppendStmt(*std::move(lowered));
  } else {
    auto lowered = LowerStraightLineBodyInto(
        *this, BeginActivationOf(*this, body_frame, HirRootStmt()));
    if (!lowered) return std::unexpected(std::move(lowered.error()));
  }

  // Close the body with a trailing return of the fall-through payload, the same
  // completion a body falling off its end carries (LRM 13.3). The completion is
  // a real body statement, not a backend-appended epilogue. A body passing its
  // result back by reference is its one return, and has no result variable to
  // fall through with.
  if (result_passing_ == Passing::kByValue) {
    body_frame.Builder().AppendStmt(
        mir::ReturnStmt{.value = BuildReturnPayload(body_frame, std::nullopt)});
  }

  code.params = std::move(params);
  code.result_type = result_type;
  return code;
}

auto ProcessLowerer::Run(
    const hir::SubroutineDecl& src, mir::CallableId callable,
    std::optional<CallableForm> member_form,
    std::optional<TakenForm> reporting_at, std::optional<ConstantForm> constant)
    -> diag::Result<mir::CallableCode> {
  switch (src.kind) {
    case hir::SubroutineKind::kTask:
    case hir::SubroutineKind::kFunction:
      break;
    // A constraint block is handed the problem of the call of `randomize()`
    // calling it (LRM 18.5), after its object, and states its constraints to
    // it; the handle is held in a local for the body to name.
    case hir::SubroutineKind::kConstraintBlock:
    case hir::SubroutineKind::kStaticConstraintBlock:
      return LowerSubroutine(
          src, member_form, {},
          [&](mir::CallableCode&, CallableBindings& bindings, WalkFrame& frame,
              std::vector<mir::LocalId>& params) -> diag::Result<void> {
            mir::CompilationUnit& unit = Owner().Unit();
            const mir::TypeId handed =
                *ConstraintProblemParamTypeOf(unit, src.kind);
            const mir::LocalId param = bindings.DeclareAnonymous(handed);
            params.push_back(param);
            mir::Builder block = frame.Builder();
            const mir::LocalId held = DeclareLocal(
                frame, block.Add(
                           mir::MakeDerefExpr(
                               block.ReadLocal(param, handed),
                               unit.builtins.constraint_problem)));
            frame = frame.WithConstraintProblem(held);
            return {};
          });
  }
  const std::optional<mir::TypeId> report_type =
      ReportParamTypeOf(Owner().Unit(), src.kind);
  // A task is never run by a waited evaluation, so it has one form.
  if (!report_type.has_value()) {
    return LowerSubroutine(
        src, member_form, {},
        [](mir::CallableCode&, CallableBindings&, WalkFrame&,
           std::vector<mir::LocalId>&) -> diag::Result<void> { return {}; });
  }

  // A function is handed where to report what a call of it reads (LRM 9.4.2),
  // after its formals. The form a waited evaluation runs states there what its
  // body reaches as it reaches it, and is made from the same body by a lowerer
  // of its own; the form every other call runs states nothing and enters the
  // first where it is handed a report to state what it reads into, so a body
  // run for no evaluation carries nothing of what one does, and hands the
  // functions it calls none.
  //
  // Each other form is declared beside the form that enters it -- a member of
  // the class that declares the function, or of the unit where none does -- so
  // it is entered on the same object.
  const auto take = [&](const std::optional<TakenForm>& at) {
    if (at.has_value()) return at->callable;
    if (owner_ctor_frame_.current_class.cls != nullptr) {
      return Owner().Unit().TakeClassCallable(
          owner_ctor_frame_.current_class.id);
    }
    return Owner().Unit().TakeNamespaceCallable();
  };
  const auto state = [&](const std::optional<TakenForm>& at,
                         mir::CallableId form, mir::CallableCode code) {
    if (at.has_value()) {
      at->compiled->callables.emplace(form, std::move(code));
    } else if (owner_ctor_frame_.current_class.cls != nullptr) {
      Owner().Unit().StateClassCallable(form, std::nullopt, std::move(code));
    } else {
      Owner().Unit().StateCallable(form, std::move(code));
    }
    return mir::DirectTarget{mir::CallableTarget{.callable = form}};
  };

  ProcessLowerer recording_lowerer = *this;
  auto recording_code = recording_lowerer.LowerSubroutine(
      src, member_form, {},
      [&](mir::CallableCode& code, CallableBindings& bindings, WalkFrame& frame,
          std::vector<mir::LocalId>& params) -> diag::Result<void> {
        const mir::LocalId report = bindings.DeclareAnonymous(*report_type);
        params.push_back(report);
        recording_lowerer.BuildRecordingPrologue(frame, code, callable, report);
        frame =
            frame.WithEvaluationContext(ReportingEvaluation{.report = report});
        return {};
      });
  if (!recording_code) {
    return std::unexpected(std::move(recording_code.error()));
  }
  const mir::DirectTarget recording =
      state(reporting_at, take(reporting_at), *std::move(recording_code));

  // The form a constant function call runs (LRM 13.4.3) is the same body
  // acting on nothing but its value: it makes anew each variable the function
  // keeps for every call, leaves out what acts on anything else, and hands the
  // report it is handed on to the functions it calls, so each runs its own such
  // form.
  std::optional<mir::DirectTarget> evaluating_as_constant;
  if (constant.has_value()) {
    ProcessLowerer constant_lowerer = *this;
    auto constant_code = constant_lowerer.LowerSubroutine(
        src, member_form, constant->made_anew,
        [&](mir::CallableCode&, CallableBindings& bindings, WalkFrame& frame,
            std::vector<mir::LocalId>& params) -> diag::Result<void> {
          const mir::LocalId report = bindings.DeclareAnonymous(*report_type);
          params.push_back(report);
          frame = frame.WithEvaluationContext(
              ImmediateFunctionContext{.report = report});
          return {};
        });
    if (!constant_code) {
      return std::unexpected(std::move(constant_code.error()));
    }
    evaluating_as_constant =
        state(constant->at, take(constant->at), *std::move(constant_code));
  }

  return LowerSubroutine(
      src, member_form, {},
      [&](mir::CallableCode& code, CallableBindings& bindings, WalkFrame& frame,
          std::vector<mir::LocalId>& params) -> diag::Result<void> {
        const mir::LocalId report = bindings.DeclareAnonymous(*report_type);
        params.push_back(report);
        ForwardToOtherForms(
            frame, code, params, report, recording, evaluating_as_constant);
        return {};
      });
}

namespace {

// Whether each call of the subroutine makes its formals and its result for
// itself (LRM 13.3.2). One every call shares is written as the call is entered,
// which the subroutine's text does not say.
auto MakesItsVariablesAnew(const hir::SubroutineDecl& decl) -> bool {
  const auto made_anew = [](const hir::SubroutineVariable& variable) {
    return std::holds_alternative<hir::ProceduralVarId>(variable);
  };
  return std::ranges::all_of(
             decl.params,
             [&](const auto& param) { return made_anew(param.variable); }) &&
         (!decl.result_var.has_value() || made_anew(*decl.result_var));
}

}  // namespace

// A subroutine has a record exactly where it has the form a waited evaluation
// calls, which reads it.
auto ProcessLowerer::SubroutineAccessesOf(
    const hir::SubroutineDecl& src,
    std::optional<CallableForm> member_form) const
    -> diag::Result<std::optional<mir::ConstantValue>> {
  if (!ReportParamTypeOf(Owner().Unit(), src.kind).has_value()) {
    return std::nullopt;
  }
  return SummaryOf(
             src.summary, member_form,
             MakesItsVariablesAnew(src) &&
                 OnlyAccessesStorage(*this, src.summary, HirRootStmt()))
      .transform([](mir::ConstantValue record) {
        return std::optional{std::move(record)};
      });
}

void StateSubroutine(
    mir::CompilationUnit& unit, mir::CallableId callable,
    mir::CallableCode code, std::optional<mir::ConstantValue> accesses) {
  unit.StateCallable(callable, std::move(code));
  if (accesses.has_value()) {
    unit.DefineStaticData(
        mir::CallableAccesses{.callable = callable}, *std::move(accesses));
  }
}

namespace {

// The clause's test on a callee's kind and on the direction of each of its
// formals, `params`.
auto AdmitsConstantCall(hir::SubroutineKind kind, const auto& params) -> bool {
  switch (kind) {
    case hir::SubroutineKind::kFunction:
      break;
    case hir::SubroutineKind::kTask:
    case hir::SubroutineKind::kConstraintBlock:
    case hir::SubroutineKind::kStaticConstraintBlock:
      return false;
  }
  return std::ranges::all_of(params, [](const auto& param) {
    switch (param.direction) {
      case hir::ParamDirection::kInput:
        return true;
      case hir::ParamDirection::kOutput:
      case hir::ParamDirection::kInOut:
      case hir::ParamDirection::kRef:
      case hir::ParamDirection::kConstRef:
        return false;
    }
    throw InternalError("AdmitsConstantCall: unknown parameter direction");
  });
}

}  // namespace

auto AdmitsConstantCall(const hir::SubroutineDecl& decl) -> bool {
  return AdmitsConstantCall(decl.kind, decl.params);
}

auto AdmitsConstantCall(const hir::CalleeInterface& callee) -> bool {
  return AdmitsConstantCall(callee.kind, callee.params);
}

SubroutineStatics::SubroutineStatics(const hir::StructuralScope& scope)
    : scope_(&scope) {
  // A call writes only a variable. A local parameter the subroutine declares is
  // a constant (LRM 6.20.4) settled once for the object, so every call, a
  // constant function call among them, reads the object's own.
  const auto is_variable = [](const hir::StructuralDataObjectKind& kind) {
    return std::visit(
        Overloaded{
            [](const hir::StructuralVariableDecl&) { return true; },
            [](const hir::StructuralDrivenVariableDecl&) { return false; },
            [](const hir::StructuralNetDecl&) { return false; },
            [](const hir::StructuralReferenceDecl&) { return false; },
            [](const hir::StructuralGenvarDecl&) { return false; },
            [](const hir::StructuralConstructionValueDecl&) { return false; },
            [](const hir::StructuralParameterDecl&) { return false; },
            [](const hir::StructuralLocalparamDecl&) { return false; },
        },
        kind);
  };
  for (const hir::StructuralDataObjectId id :
       scope.structural_data_objects.Ids()) {
    const hir::StructuralDataObjectDecl& declared =
        scope.structural_data_objects.Get(id);
    if (declared.lexical_scope.has_value() && is_variable(declared.kind)) {
      declared_in_[*declared.lexical_scope].push_back(id);
    }
  }
}

auto SubroutineStatics::Of(
    const hir::SubroutineDecl& decl,
    const std::function<SubroutineStaticOrigin(hir::StructuralDataObjectId)>&
        origin_of) const -> std::vector<SubroutineStatic> {
  std::vector<hir::StructuralDataObjectId> own;
  std::vector<hir::ProceduralScopeId> unvisited{decl.body.root_scope};
  while (!unvisited.empty()) {
    const hir::ProceduralScopeId at = unvisited.back();
    unvisited.pop_back();
    if (const auto declared = declared_in_.find(at);
        declared != declared_in_.end()) {
      own.insert(own.end(), declared->second.begin(), declared->second.end());
    }
    const hir::ProceduralScopeDecl& scope = scope_->procedural_scopes.Get(at);
    unvisited.insert(
        unvisited.end(), scope.child_scopes.begin(), scope.child_scopes.end());
  }
  std::ranges::sort(own);
  std::vector<SubroutineStatic> kept;
  for (const hir::StructuralDataObjectId id : own) {
    const hir::StructuralDataObjectDecl& declared =
        scope_->structural_data_objects.Get(id);
    kept.push_back(
        SubroutineStatic{
            .origin = origin_of(id),
            .name = declared.name,
            .type = declared.type});
  }
  return kept;
}

void ProcessLowerer::RegisterConstructorFormals(
    const hir::SubroutineDecl& ctor, const WalkFrame& frame,
    std::vector<mir::LocalId>& params) {
  const diag::FailureContext at(ctor.span);
  OpenActivationScope(*this, frame, DeclaredAhead(ctor));
  for (const auto& param : ctor.params) {
    // A constructor is a class method, automatic (LRM 8.6), so each formal is
    // a variable of its body.
    const auto* var = std::get_if<hir::ProceduralVarId>(&param.variable);
    if (var == nullptr) {
      throw InternalError(
          "ProcessLowerer::RegisterConstructorFormals: a constructor's formal "
          "is kept beyond its body, though a class method is automatic (LRM "
          "8.6) -- please report this as a bug");
    }
    switch (param.direction) {
      case hir::ParamDirection::kInput:
        params.push_back(DeclareParameterVar(
            *this, frame, *var, ctor.body.code.procedural_vars.Get(*var)));
        break;
      case hir::ParamDirection::kRef:
      case hir::ParamDirection::kConstRef: {
        const hir::ProceduralVarDecl& declared =
            ctor.body.code.procedural_vars.Get(*var);
        params.push_back(DeclareReferenceFormal(
            *frame.bindings, *var, declared,
            *ParamTypeOf(
                Owner().Unit(), Owner().TranslateType(declared.type),
                param.direction)));
        break;
      }
      case hir::ParamDirection::kOutput:
      case hir::ParamDirection::kInOut:
        throw InternalError(
            "ProcessLowerer::RegisterConstructorFormals: a construction "
            "carries nothing back to an 'output' or 'inout' actual, and "
            "AST-to-HIR refuses a constructor declaring one");
    }
  }
}

auto ProcessLowerer::LowerConstructorBodyInto(
    const hir::SubroutineDecl& ctor, const WalkFrame& frame)
    -> diag::Result<void> {
  const diag::FailureContext at(ctor.span);
  return LowerStraightLineBodyInto(
      *this, BeginActivationOf(*this, frame, HirRootStmt()));
}

auto ProcessLowerer::BuildConstructionReport(
    const hir::SubroutineDecl& ctor, const WalkFrame& frame,
    mir::LocalId report) -> diag::Result<void> {
  const diag::FailureContext at(ctor.span);
  const mir::CompilationUnit& unit = Owner().Unit();
  // Only a waited evaluation asks a construction what it accesses, and that
  // runs it, so whether it does anything beside is left unsaid.
  constexpr bool kOnlyAccessesStorage = false;
  auto record = SummaryOf(
      ctor.summary, CallableForm::kInstanceMember, kOnlyAccessesStorage);
  if (!record) return std::unexpected(std::move(record.error()));
  const mir::ConstantId interned = InternSummary(unit, *std::move(record));
  mir::Builder block = frame.Builder();
  mir::Block asked;
  mir::Builder asking = block.Into(asked);
  StateBodyAccesses(
      unit, asking, report, support::BuiltinFn::kAccessReportReportCellsRead,
      mir::BuildConstantAddress(unit, interned, asking),
      asking.Read(asking.Add(MakeSelfRefExpr(frame))));
  const mir::ExprId handed = BuildReportHanded(unit, block, report);
  block.AppendIfThen(handed, std::move(asked));
  return {};
}

void ProcessLowerer::BuildRecordingPrologue(
    const WalkFrame& frame, const mir::CallableCode& code,
    mir::CallableId callable, mir::LocalId report) {
  const mir::CompilationUnit& unit = Owner().Unit();
  mir::Builder block = frame.Builder();
  // A waited evaluation runs the function, since it needs its value, and the
  // function states the cells its text reads, on what it runs on, before its
  // body states what it reaches through a handle. A function of a namespace
  // unit runs on nothing, and its record names what it reads by address.
  std::optional<mir::ExprId> on;
  if (runs_on_.has_value()) {
    on = block.ReadLocal(*runs_on_, code.locals.Get(*runs_on_).type);
  }
  StateBodyAccesses(
      unit, block, report, support::BuiltinFn::kAccessReportReportCellsRead,
      mir::BuildDataAddress(
          unit,
          mir::StaticDataAddress(
              unit, mir::CallableAccesses{.callable = callable}),
          block),
      on);
}

void ProcessLowerer::ForwardToOtherForms(
    const WalkFrame& frame, const mir::CallableCode& code,
    std::span<const mir::LocalId> params, mir::LocalId report,
    mir::DirectTarget recording, std::optional<mir::DirectTarget> constant) {
  const mir::CompilationUnit& unit = Owner().Unit();
  mir::Builder block = frame.Builder();
  // Another form is entered on the object this one was, and handed every other
  // parameter as it was handed them; what it answers is this one's answer.
  const auto enter = [&](mir::Builder at, mir::DirectTarget form) {
    mir::Direct callee{.target = form};
    std::vector<mir::ExprId> arguments;
    arguments.reserve(params.size());
    for (const mir::LocalId param : params) {
      const mir::ExprId value =
          at.ReadLocal(param, code.locals.Get(param).type);
      if (param == code.receiver) {
        callee.receiver = BuildObjectDeref(unit, at, value);
        continue;
      }
      arguments.push_back(value);
    }
    const mir::ExprId call = at.Add(
        mir::MakeCallExpr(
            std::move(callee), std::move(arguments), result_type_));
    if (result_type_ == unit.builtins.void_type) {
      at.AppendStmt(mir::ExprStmt{.expr = call});
      at.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
    } else {
      at.AppendStmt(mir::ReturnStmt{.value = call});
    }
  };
  mir::Block forwarding;
  mir::Builder forwarding_builder = block.Into(forwarding);
  const mir::ExprId evaluates_as_constant = forwarding_builder.Add(
      mir::MakeBinary(
          unit, forwarding_builder.Body(), mir::BinaryOp::kInequality,
          BuildReportCall(
              unit, forwarding_builder, report,
              support::BuiltinFn::kAccessReportEvaluatesAsConstant, {},
              unit.builtins.machine_int64),
          mir::BuildMachineIntLiteral(unit, forwarding_builder, 0),
          unit.builtins.machine_bool));
  mir::Block as_constant;
  if (constant.has_value()) {
    enter(forwarding_builder.Into(as_constant), *constant);
  }
  mir::Block recorded;
  enter(forwarding_builder.Into(recorded), recording);
  forwarding_builder.AppendStmt(
      mir::IfStmt{
          .condition = evaluates_as_constant,
          .then_scope = forwarding_builder.AddScope(std::move(as_constant)),
          .else_scope = forwarding_builder.AddScope(std::move(recorded))});
  const mir::ExprId handed = BuildReportHanded(unit, block, report);
  block.AppendIfThen(handed, std::move(forwarding));
}

auto ProcessLowerer::BuildReturnPayload(
    const WalkFrame& frame, std::optional<mir::ExprId> explicit_value)
    -> std::optional<mir::ExprId> {
  mir::Builder block = frame.Builder();
  const mir::Type& result_ty = Owner().Unit().types.Get(result_type_);
  const mir::TypeId payload_type =
      result_ty.Is<mir::CoroutineType>()
          ? result_ty.Get<mir::CoroutineType>().payload
          : result_type_;
  if (payload_type == Owner().Unit().builtins.void_type) return std::nullopt;

  mir::CompilationUnit& unit = Owner().Unit();
  std::vector<mir::ExprId> components;
  const auto read = [&](mir::Expr place) {
    return PathValue(
        unit, block,
        AccessPath{.owner = block.Add(std::move(place)), .descent = {}});
  };
  // A return's value is the result, bound as the result is passed; a body
  // falling off its end completes with its result variable (LRM 13.4.1).
  if (explicit_value.has_value()) {
    components.push_back(*explicit_value);
  } else if (result_var_.has_value()) {
    components.push_back(
        read(LowerSubroutineVariableExpr(*this, frame, *result_var_)));
  }
  for (const hir::SubroutineVariable& output : output_vars_) {
    components.push_back(
        read(LowerSubroutineVariableExpr(*this, frame, output)));
  }
  return block.Add(
      mir::Expr{
          .data = mir::CompositeExpr{.parts = std::move(components)},
          .type = payload_type});
}

auto ProcessLowerer::ControlCellOf(hir::ControlledAssertionId assertion) const
    -> const StaticCellBinding& {
  const auto found = controls_.find(assertion);
  if (found == controls_.end()) {
    throw InternalError(
        "ProcessLowerer::ControlCellOf: a statement the assertion control "
        "tasks select was given no control cell");
  }
  return found->second;
}

auto ProcessLowerer::EntersNamedScope(hir::StmtId stmt) const -> bool {
  return cancellable_body_.has_value() &&
         hir_to_mir::EntersNamedScope(
             std::get<CancellableBodyCell>(cancellable_body_->of).scopes,
             *hir_body_, stmt);
}

auto ProcessLowerer::CancellableBody() const -> const StaticCellBinding& {
  if (!cancellable_body_.has_value()) {
    throw InternalError(
        "ProcessLowerer::CancellableBody: a body a named scope is entered in "
        "keeps no list of its activations");
  }
  return *cancellable_body_;
}

auto ProcessLowerer::ProcessPosition() const -> const StaticCellBinding& {
  if (!process_position_.has_value()) {
    throw InternalError(
        "ProcessLowerer::ProcessPosition: a static process entering a named "
        "scope keeps no position");
  }
  return *process_position_;
}

auto ProcessLowerer::ControlPlace(
    const WalkFrame& frame, hir::ControlledAssertionId assertion) const
    -> mir::ExprId {
  const StaticCellBinding& binding = ControlCellOf(assertion);
  return frame.Builder().Add(BuildStaticStorageAccess(
      Owner().Unit(), frame, binding.home, binding.cell_type,
      mir::EnclosingHops{}));
}

}  // namespace lyra::lowering::hir_to_mir

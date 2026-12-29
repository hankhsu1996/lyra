#include "lyra/lowering/hir_to_mir/concurrent_assertion.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <iterator>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/fixed_name.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/assertion_control.hpp"
#include "lyra/lowering/hir_to_mir/attempts_layout.hpp"
#include "lyra/lowering/hir_to_mir/attempts_table.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/clocking_event_processes.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/saved_values.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/saved_operands.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/assertions.hpp"
#include "lyra/lowering/hir_to_mir/statement/assignment.hpp"
#include "lyra/lowering/hir_to_mir/statement/blocks.hpp"
#include "lyra/lowering/hir_to_mir/statement/disable.hpp"
#include "lyra/lowering/hir_to_mir/statement/timing.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_bring_up.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

auto KeptWord(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AttemptsCell& cell) -> mir::ExprId {
  return frame.Builder().Read(AttemptsCellPlace(unit, frame, cell));
}

void KeepWord(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AttemptsCell& cell, mir::ExprId value) {
  mir::Builder block = frame.Builder();
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeAssignExpr(
                  unit.builtins, AttemptsCellPlace(unit, frame, cell),
                  value))});
}

auto WordsDiffer(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId lhs,
    mir::ExprId rhs) -> mir::ExprId {
  return block.Add(
      mir::MakeBinary(
          unit, block.Body(), mir::BinaryOp::kInequality, lhs, rhs,
          unit.builtins.machine_bool));
}

auto WordsEqual(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId lhs,
    mir::ExprId rhs) -> mir::ExprId {
  return block.Add(
      mir::MakeBinary(
          unit, block.Body(), mir::BinaryOp::kEquality, lhs, rhs,
          unit.builtins.machine_bool));
}

auto WordIs(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId word,
    std::uint64_t value) -> mir::ExprId {
  return WordsEqual(
      unit, block, word, mir::BuildMachineWord(unit, block, value));
}

// The two dispositions a concurrent assertion carries, read as what this
// lowering needs of them: an assert or assume owes the tool's own report where
// the source wrote no fail statement, and a coverage goal owes none (LRM
// 16.14.1, 16.14.3).
struct AssertionDispositions {
  const hir::PropertySpec* spec = nullptr;
  std::optional<hir::ActionStatement> pass_stmt;
  std::optional<hir::ActionStatement> fail_stmt;
  std::optional<hir::AssertionDirective> reports_as;
  hir::ControlledAssertionId control;
};

auto DispositionsOf(const hir::ConcurrentAssertion& assertion)
    -> AssertionDispositions {
  return std::visit(
      Overloaded{
          [](const hir::ConcurrentAssertStmt& check) {
            return AssertionDispositions{
                .spec = &check.spec,
                .pass_stmt = check.pass_stmt,
                .fail_stmt = check.fail_stmt,
                .reports_as = check.directive,
                .control = check.control};
          },
          [](const hir::ConcurrentCoverStmt& cover) {
            return AssertionDispositions{
                .spec = &cover.spec,
                .pass_stmt = cover.pass_stmt,
                .fail_stmt = std::nullopt,
                .reports_as = std::nullopt,
                .control = cover.control};
          }},
      assertion);
}

// What one outcome selects (LRM 16.14.1): the statements the source wrote for
// it, the tool's own report where a false result reached none, or nothing.
struct RunsStatements {
  hir::ActionStatement action;
};
struct RunsDefaultReport {
  hir::AssertionDirective directive;
};
struct RunsNothing {};
using ActionArm = std::variant<RunsStatements, RunsDefaultReport, RunsNothing>;

// A pass statement is what a true result selects, and nothing stands in for it.
auto PassArmOf(
    const hir::ProceduralBody& body, const AssertionDispositions& dispositions)
    -> ActionArm {
  if (HasRealArm(body, dispositions.pass_stmt)) {
    return RunsStatements{.action = *dispositions.pass_stmt};
  }
  return RunsNothing{};
}

// A fail statement takes the place of the tool's own report, which is what a
// false result selects where the source wrote no else clause (LRM 16.14.1); a
// null one runs nothing. A coverage goal has neither, because an attempt that
// does not succeed is not a failure (LRM 16.14.3).
auto FailArmOf(
    const hir::ProceduralBody& body, const AssertionDispositions& dispositions)
    -> ActionArm {
  if (dispositions.fail_stmt.has_value()) {
    if (HasRealArm(body, dispositions.fail_stmt)) {
      return RunsStatements{.action = *dispositions.fail_stmt};
    }
    return RunsNothing{};
  }
  if (dispositions.reports_as.has_value()) {
    return RunsDefaultReport{.directive = *dispositions.reports_as};
  }
  return RunsNothing{};
}

// Whether an outcome selecting `arm` runs anything.
auto Acts(const ActionArm& arm) -> bool {
  return std::visit(
      Overloaded{
          [](const RunsStatements&) { return true; },
          [](const RunsDefaultReport&) { return true; },
          [](const RunsNothing&) { return false; }},
      arm);
}

// The outcomes that run something, as `support::kAssertion*` bits.
auto ActingOutcomes(
    const hir::ProceduralBody& body, const AssertionDispositions& dispositions)
    -> std::uint64_t {
  std::uint64_t acting = 0;
  if (Acts(PassArmOf(body, dispositions))) acting |= support::kAssertionPasses;
  if (Acts(FailArmOf(body, dispositions))) acting |= support::kAssertionFails;
  return acting;
}

// Whether what an outcome selecting `arm` runs can stop before it ends. The
// tool's own report is a severity task, which never waits (LRM 20.10).
auto CanStop(const ActionArm& arm) -> bool {
  return std::visit(
      Overloaded{
          [](const RunsStatements& statements) {
            return statements.action.can_stop;
          },
          [](const RunsDefaultReport&) { return false; },
          [](const RunsNothing&) { return false; }},
      arm);
}

// `numbers` as the array of machine integers an entry reads them from.
auto MachineIntArray(
    const mir::CompilationUnit& unit, mir::Builder block,
    std::span<const std::int64_t> numbers) -> mir::ExprId {
  std::vector<mir::ExprId> literals;
  literals.reserve(numbers.size());
  for (const std::int64_t number : numbers) {
    literals.push_back(mir::BuildMachineIntLiteral(unit, block, number));
  }
  return mir::BuildMachineIntArray(unit, block, std::move(literals));
}

// The closure an action's body is built as: one that can stop is handed over
// to the coroutine it runs as, one that cannot is lent for a call.
auto ActionClosureKind(bool can_stop) -> support::ClosureKind {
  return can_stop ? support::ClosureKind::kFnOnce : support::ClosureKind::kFn;
}

// Runs `body`, an action's closure built as its kind says, as an execution of
// its own from where `frame` stands: started where it can stop, called to its
// end where it cannot. It is the assertion's, written at `written_at` as
// `described` says.
void AppendActionRun(
    ProcessLowerer& action, const WalkFrame& frame, ClosureBuilder& body,
    bool can_stop, source::SpanId written_at,
    const ProcedureDescription& described) {
  mir::Builder block = frame.Builder();
  if (can_stop) {
    const mir::ExprId started = block.Add(body.BuildCallOnce());
    block.AppendStmt(
        mir::ExprStmt{
            .expr = BuildAssertionActionStart(
                action.Owner(), frame, started, written_at, described)});
    return;
  }
  const mir::ExprId lent = BuildBorrowedClosure(
      action.Owner().Unit(), block,
      MaterializedTemporary(frame, block.Add(body.BuildVoid())));
  block.AppendStmt(
      mir::ExprStmt{
          .expr = BuildAssertionActionCall(
              action.Owner(), frame, lent, written_at, described)});
}

// Runs the statement `arm` an attempt's answer selects from where `frame`
// stands, as an execution of its own (LRM 16.3, 16.14.1), which reads what the
// attempt saved as the code there does (LRM 16.14.6.1).
auto LowerActionInto(
    ProcessLowerer& action, const WalkFrame& frame, const ActionArm& arm,
    source::SpanId written_at, const ProcedureDescription& described)
    -> diag::Result<void> {
  if (!Acts(arm)) return {};
  const bool can_stop = CanStop(arm);
  ClosureBuilder body(
      action.Owner().Unit(), frame, ActionClosureKind(can_stop));
  const WalkFrame body_frame = body.Frame().WithRunsAsFunctionCall(false);
  auto appended = std::visit(
      Overloaded{
          [&](const RunsStatements& statements) -> diag::Result<void> {
            const hir::StmtId stmt = statements.action.stmt;
            auto lowered = action.LowerStmt(
                action.HirBody().stmts.Get(stmt),
                BeginActivationOf(action, body_frame, stmt));
            if (!lowered) return std::unexpected(std::move(lowered.error()));
            body.Body().AppendStmt(*std::move(lowered));
            return {};
          },
          [&](const RunsDefaultReport& report) -> diag::Result<void> {
            AppendDefaultReport(action, body_frame, report.directive);
            return {};
          },
          [](const RunsNothing&) -> diag::Result<void> { return {}; }},
      arm);
  if (!appended) return std::unexpected(std::move(appended.error()));
  AppendActionRun(action, frame, body, can_stop, written_at, described);
  return {};
}

// What each attempt of an assertion evaluates and the statement each outcome of
// it selects, with where and as what the source writes the assertion, which
// each execution of one is.
struct AttemptCode {
  const hir::PropertySpec* spec = nullptr;
  hir::ControlledAssertionId control;
  ActionArm pass;
  ActionArm fail;
  source::SpanId written_at;
  ProcedureDescription described;
};

// The statement an attempt of `code` that came to `outcome` runs.
auto ArmOf(const AttemptCode& code, std::uint64_t outcome) -> const ActionArm& {
  return outcome == support::kAssertionFails ? code.fail : code.pass;
}

// One item attached to a sequence's match, run where `frame` stands as the
// match ends (LRM 16.10, 16.11): an assignment or an increment of a local
// variable made there, or a subroutine call, what it is passed by value
// evaluated there, kept for the Reactive region of the slot and made there as
// an execution of its own, as an action block's statement is.
auto LowerMatchItemInto(
    ProcessLowerer& action, const WalkFrame& frame, const hir::MatchItem& item,
    source::SpanId written_at, const ProcedureDescription& described)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  const hir::ProceduralBody& body = action.HirBody();
  const auto* call = std::get_if<hir::CallExpr>(
      &hir::IgnoreStaticMemberBase(body.code.exprs, item.expr).data);
  if (call == nullptr) {
    auto made = LowerExprStmt(action, frame, hir::ExprStmt{.expr = item.expr});
    if (!made) return std::unexpected(std::move(made.error()));
    frame.Builder().AppendStmt(*std::move(made));
    return {};
  }
  std::vector<hir::ExprId> operands;
  for (const std::optional<hir::ExprId>& argument : call->arguments) {
    if (argument.has_value()) operands.push_back(*argument);
  }
  const ArgumentsEvaluatedEarlier arguments{
      .operands = operands, .statement = &frame};
  return KeepForRegion(
      action.Owner(), frame, support::BuiltinFn::kReactiveEffects,
      [&](const WalkFrame& reactive) -> diag::Result<void> {
        ClosureBuilder execution(
            unit, reactive, ActionClosureKind(item.can_stop));
        auto made = LowerExprStmt(
            action,
            execution.Frame()
                .WithRunsAsFunctionCall(false)
                .WithReadsAsOf(ReadsAsOf::kNow)
                .WithArgumentsEvaluatedEarlier(&arguments),
            hir::ExprStmt{.expr = item.expr});
        if (!made) return std::unexpected(std::move(made.error()));
        execution.Body().AppendStmt(*std::move(made));
        AppendActionRun(
            action, reactive, execution, item.can_stop, written_at, described);
        return {};
      });
}

// What the conditions an attempt tests between its ticks read: the disable
// condition, which LRM 16.12 tests at any time between the start of an attempt
// and its end, and each asynchronous abort condition, which LRM 16.12.14 tests
// at every time step. Neither is made of ticks, so what they read is watched
// for change rather than read at the clock: a reset that rises and falls
// between two ticks is low at every tick an attempt reads, and still preempts
// every attempt it spans.
auto ReadBetweenTicks(
    const hir::PropertySpec& spec,
    std::span<const hir::StaticPrefix> abort_sensitivity)
    -> std::vector<hir::StaticPrefix> {
  std::vector<hir::StaticPrefix> read;
  if (spec.disable.has_value()) {
    std::ranges::copy(spec.disable->sensitivity, std::back_inserter(read));
  }
  std::ranges::copy(abort_sensitivity, std::back_inserter(read));
  return read;
}

// The storage the text of those conditions names that an attempt does not read
// as it saved it. An attempt reads its own saved copy of each variable it saved
// (LRM 16.14.6.1), so a later change to the variable reaches no attempt.
auto UnsavedReadBetweenTicks(
    const ProcessLowerer& action, const hir::PropertySpec& spec,
    std::span<const hir::StaticPrefix> abort_sensitivity,
    std::span<const SavedOperand> saved) -> std::vector<hir::StaticPrefix> {
  std::vector<hir::StaticPrefix> unsaved;
  for (const hir::StaticPrefix& static_prefix :
       ReadBetweenTicks(spec, abort_sensitivity)) {
    const auto* var = std::get_if<hir::ProceduralVarRef>(&static_prefix.cell);
    const bool is_saved =
        var != nullptr &&
        std::ranges::any_of(saved, [&](const SavedOperand& operand) {
          return ProceduralVarRead(
                     action.HirExprs().Get(operand.reads.front())) == var->var;
        });
    if (!is_saved) unsaved.push_back(static_prefix);
  }
  return unsaved;
}

// The process that tests, between the ticks of an attempt, the conditions
// tested there: what `write_pass` writes, over and over, each pass stopping
// once. It is handed the frame of a pass and the block ahead of them all.
auto LowerBetweenTicksWatcher(
    ProcessLowerer& action, const WalkFrame& ctor_frame,
    const std::function<diag::Result<void>(const WalkFrame&, mir::Builder)>&
        write_pass) -> diag::Result<mir::CallableCode> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  mir::CallableCode code = mir::CallableCode::Defined(ctor_frame.span);
  CallableBindings bindings(unit, code);
  const mir::LocalId self_id = bindings.Declare(
      ReceiverOrigin{}, ctor_frame.current_class.cls->self_pointer_type);

  mir::Block body_block;
  const WalkFrame body_frame =
      ctor_frame.WithBindings(&bindings).WithBlock(&body_block);
  mir::Builder entry_builder(code.Body(), body_frame.span);
  auto written = write_pass(body_frame, entry_builder);
  if (!written) return std::unexpected(std::move(written.error()));

  const mir::BlockId body_scope_id =
      entry_builder.AddScope(std::move(body_block));
  entry_builder.AppendStmt(
      mir::ForStmt{
          .init = {},
          .condition = std::nullopt,
          .step = {},
          .scope = body_scope_id});
  entry_builder.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  code.params = {self_id};
  code.result_type = unit.builtins.coroutine_void;
  return code;
}

// Whether `condition` holds as `frame` reads variables, evaluated stating what
// it reaches where `frame` is of an evaluation that does.
auto ConditionHolds(
    ProcessLowerer& action, const WalkFrame& frame, hir::ExprId condition)
    -> diag::Result<mir::ExprId> {
  const auto evaluated = [&](const WalkFrame& at) -> diag::Result<mir::ExprId> {
    auto value = action.LowerExpr(action.HirExprs().Get(condition), at);
    if (!value) return std::unexpected(std::move(value.error()));
    return at.Builder().Add(*std::move(value));
  };
  const std::optional<mir::LocalId> report = frame.ReportingTo();
  auto value =
      report.has_value()
          ? EvaluatedReporting(action.Owner(), frame, *report, evaluated)
          : evaluated(frame);
  if (!value) return value;
  return ReduceToCondition(action.Owner().Unit(), frame.Builder(), *value);
}

// Asks for the steps an asynchronous abort's `condition` holds in as things
// stand (LRM 16.12.14), which may be this time step, the next, both or neither.
// One holds in this by the variables it names as they were before it and all
// else as it is now, such as what a function it calls reads (LRM 16.5.1), and
// in the next by everything as it is now. A step ends what stands under an
// abort that holds, so asking only where one does lets the steps come to an
// end.
auto AskWhereAbortHolds(
    ProcessLowerer& action, const WalkFrame& frame, hir::ExprId condition,
    const std::function<diag::Result<void>(const WalkFrame&)>& ask_for_this,
    const std::function<diag::Result<void>(const WalkFrame&)>& ask_for_next)
    -> diag::Result<void> {
  const auto ask_where = [&](ReadsAsOf when,
                             const auto& ask) -> diag::Result<void> {
    auto holds = ConditionHolds(action, frame.WithReadsAsOf(when), condition);
    if (!holds) return std::unexpected(std::move(holds.error()));
    mir::Block asks;
    auto asked = ask(frame.WithBlock(&asks));
    if (!asked) return asked;
    frame.Builder().AppendIfThen(*holds, std::move(asks));
    return {};
  };
  auto asked = ask_where(ReadsAsOf::kPreponed, ask_for_this);
  if (!asked) return asked;
  return ask_where(ReadsAsOf::kNow, ask_for_next);
}

// Keeps the statement `arm` of `code` for the Reactive region of the time step
// `frame`'s code runs in.
auto KeepActionForReactive(
    ProcessLowerer& action, const WalkFrame& frame, const ActionArm& arm,
    const AttemptCode& code) -> diag::Result<void> {
  return KeepForRegion(
      action.Owner(), frame, support::BuiltinFn::kReactiveEffects,
      [&](const WalkFrame& reactive) {
        return LowerActionInto(
            action, reactive, arm, code.written_at, code.described);
      });
}

// A function of the class `ctor_frame` names an object of, taking a parameter
// of each of `takes` and returning nothing, whose body is what `write`, handed
// the parameters, writes. Only what checks the assertion calls it, which the
// design's activation starts.
auto LowerOwnFunctionOf(
    UnitLowerer& unit_lowerer, const WalkFrame& ctor_frame,
    std::span<const mir::TypeId> takes,
    const std::function<diag::Result<void>(
        const WalkFrame&, std::span<const mir::LocalId>)>& write)
    -> diag::Result<mir::CallableCode> {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::CallableCode code = mir::CallableCode::Defined(ctor_frame.span);
  CallableBindings bindings(unit, code);
  std::vector<mir::LocalId> params;
  params.reserve(takes.size());
  code.params = {bindings.Declare(
      ReceiverOrigin{}, ctor_frame.current_class.cls->self_pointer_type)};
  for (const mir::TypeId type : takes) {
    params.push_back(bindings.Declare(
        SynthesizedOrigin{
            .owner_site = unit_lowerer.NextSynthesizedSite(), .ordinal = 0},
        type));
  }
  std::ranges::copy(params, std::back_inserter(code.params));
  code.result_type = unit.builtins.void_type;
  const WalkFrame frame = ctor_frame.WithBindings(&bindings)
                              .WithBlock(&code.Body())
                              .WithRunsAsFunctionCall(true)
                              .WithMayRunBeforeActivation(false);
  auto written = write(frame, params);
  if (!written) return std::unexpected(std::move(written.error()));
  frame.Builder().AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  return code;
}

// The same taking nothing.
auto LowerOwnFunction(
    UnitLowerer& unit_lowerer, const WalkFrame& ctor_frame,
    const std::function<diag::Result<void>(const WalkFrame&)>& write)
    -> diag::Result<mir::CallableCode> {
  return LowerOwnFunctionOf(
      unit_lowerer, ctor_frame, {},
      [&](const WalkFrame& frame, std::span<const mir::LocalId>) {
        return write(frame);
      });
}

// The scopes of the body the assertion `control` stands in, from the outermost
// down.
auto ScopesAround(
    const ProcessLowerer& process, hir::ControlledAssertionId control)
    -> const std::vector<hir::ProceduralScopeId>& {
  return std::get<AssertionControlCell>(process.ControlCellOf(control).of)
      .within;
}

// How the attempts of the assertion `control` are laid out, null where nothing
// is owed for one.
auto AttemptsOf(
    const ProcessLowerer& process, hir::ControlledAssertionId control)
    -> const AttemptsLayout* {
  return std::get<AssertionControlCell>(process.ControlCellOf(control).of)
      .attempts.get();
}

// The code of each attempt of an assertion, which starts the statement its
// outcome selects.
auto AssertionAttemptCode(
    const hir::ProceduralBody& body, const hir::ConcurrentAssertion& assertion,
    source::SpanId written_at) -> AttemptCode {
  const AssertionDispositions dispositions = DispositionsOf(assertion);
  return AttemptCode{
      .spec = dispositions.spec,
      .control = dispositions.control,
      .pass = PassArmOf(body, dispositions),
      .fail = FailArmOf(body, dispositions),
      .written_at = written_at,
      .described =
          DescriptionOf(body.controlled_assertions.Get(dispositions.control))};
}

// The generation of the assertion's control now, which a Kill moves on (LRM
// 20.11).
auto GenerationNow(
    ProcessLowerer& action, const WalkFrame& frame,
    hir::ControlledAssertionId control) -> mir::ExprId {
  return frame.Builder().Add(
      mir::MakeCallExpr(
          mir::Direct{
              .target = support::BuiltinFn::kAssertionControlGeneration,
              .receiver = action.ControlPlace(frame, control)},
          {}, action.Owner().Unit().builtins.machine_word));
}

// Does what `end` writes, ending every attempt in flight, where the disable
// condition of `spec` holds now.
auto EndWhereDisabled(
    ProcessLowerer& action, const WalkFrame& frame,
    const hir::PropertySpec& spec,
    const std::function<void(const WalkFrame&)>& end) -> diag::Result<void> {
  auto disabled = ConditionHolds(action, frame, spec.disable->condition);
  if (!disabled) return std::unexpected(std::move(disabled.error()));
  mir::Block ends;
  end(frame.WithBlock(&ends));
  frame.Builder().AppendIfThen(*disabled, std::move(ends));
  return {};
}

// Calls the function `callable` of the object `frame`'s code is a body of.
void CallOwnFunction(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::CallableId callable) {
  frame.Builder().AppendStmt(
      mir::ExprStmt{
          .expr = BuildOwnCallExpr(
              unit, frame, callable, {}, unit.builtins.void_type)});
}

// Has what `write` writes, a function of its own, run as the run ends, by a
// call handed over in the block of `activate_frame`, the code the design
// activates by.
auto RunAtTraceEnd(
    ProcessLowerer& action, const WalkFrame& ctor_frame,
    const WalkFrame& activate_frame,
    const std::function<diag::Result<void>(const WalkFrame&)>& write)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  auto runs = LowerOwnFunction(action.Owner(), ctor_frame, write);
  if (!runs) return std::unexpected(std::move(runs.error()));
  const mir::CallableId callable = unit.AddClassCallable(
      ctor_frame.current_class.id, std::nullopt, *std::move(runs));
  mir::Builder block = activate_frame.Builder();
  ClosureBuilder call(unit, activate_frame, support::ClosureKind::kFn);
  CallOwnFunction(unit, call.Frame(), callable);
  const mir::ExprId kept = BuildKeptClosure(unit, block, call.BuildVoid());
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeRuntimeCall(
                  unit, block,
                  mir::Direct{.target = support::BuiltinFn::kSubmitAtTraceEnd},
                  {kept}, unit.builtins.void_type))});
  return {};
}

// Ends the attempts in flight that the disable condition of `code` holds of
// now, and of those that begin at the step where `begins` says some do (LRM
// 16.12). A condition reading what an attempt saved is asked of each. Any other
// holds of all or of none, and where it holds `then` writes what follows.
auto EndDisabledAttempts(
    ProcessLowerer& action, const WalkFrame& frame, const AttemptCode& code,
    const AttemptsLayout& layout, AttemptsTable& table,
    std::optional<mir::LocalId> begins,
    const std::function<void(const WalkFrame&)>& then) -> diag::Result<void> {
  if (!code.spec->disable.has_value()) return {};
  if (!layout.read_by_disable.empty()) {
    return table.EndWhere(frame, begins, [&](const WalkFrame& each) {
      return ConditionHolds(action, each, code.spec->disable->condition);
    });
  }
  return EndWhereDisabled(action, frame, *code.spec, [&](const WalkFrame& at) {
    table.End(at, begins);
    then(at);
  });
}

// Ends the attempts in flight where a Kill has come since the last step, which
// `generation` tells (LRM 20.11).
void EndKilledAttempts(
    ProcessLowerer& action, const WalkFrame& frame,
    hir::ControlledAssertionId control, AttemptsTable& table,
    const AttemptsCell& generation) {
  const mir::CompilationUnit& unit = action.Owner().Unit();
  const mir::TypeId word_type = unit.builtins.machine_word;
  mir::Builder block = frame.Builder();
  const mir::LocalId now =
      DeclareLocal(frame, GenerationNow(action, frame, control));
  mir::Block killed;
  const WalkFrame at_kill = frame.WithBlock(&killed);
  table.End(at_kill, std::nullopt);
  KeepWord(
      unit, at_kill, generation, at_kill.Builder().ReadLocal(now, word_type));
  block.AppendIfThen(
      WordsDiffer(
          unit, block, KeptWord(unit, frame, generation),
          block.ReadLocal(now, word_type)),
      std::move(killed));
}

// Writes one step of the assertion of `code`, whose attempts `table` holds:
// what ended the ones in flight since the last step is seen first, then, where
// the leading clock ticks, what begins there joins them if the control has the
// assertion checked and allows some outcome its statement, all as they stand
// now (LRM 16.12, 20.11): the attempt of a static assertion, or one for each
// instance of a statement that has matured, which come to nothing if it has
// not. A subroutine a match calls is called whatever is allowed a statement
// (LRM 16.11), so an attempt that can come to one begins either way. Where one
// is in flight afterwards, what tests the conditions between ticks is told.
auto WriteTableStep(
    ProcessLowerer& action, const WalkFrame& unbound,
    hir::ControlledAssertionId control, const AttemptCode& code,
    const AttemptsLayout& layout, AttemptsTable& table,
    const AttemptsCells& cells, const AttemptsStep& step)
    -> diag::Result<void> {
  const mir::CompilationUnit& unit = action.Owner().Unit();
  const mir::TypeId word_type = unit.builtins.machine_word;
  const mir::TypeId bool_type = unit.builtins.machine_bool;
  const WalkFrame frame = table.DeclareSaved(unbound);
  mir::Builder block = frame.Builder();
  // An instance matures in the time step its statement is reached in, which may
  // be after the leading clock was heard to tick in it (LRM 16.14.6).
  std::optional<mir::LocalId> begin_matured;
  if (layout.matured.has_value()) {
    const hir::AssertionClockId leading = layout.clocks.front();
    const std::array ticks{
        block.ReadLocal(step.ticks.at(leading), bool_type),
        block.ReadLocal(step.ticked_already.at(leading), bool_type)};
    begin_matured = DeclareLocal(frame, AnyHolds(unit, block, ticks));
  }
  auto ended = EndDisabledAttempts(
      action, frame, code, layout, table, begin_matured,
      [](const WalkFrame& at) {
        at.Builder().AppendStmt(mir::ReturnStmt{.value = std::nullopt});
      });
  if (!ended) return ended;

  if (cells.generation.has_value()) {
    EndKilledAttempts(action, frame, control, table, *cells.generation);
  }

  const mir::LocalId allowed = ReadAllowed(action, frame, control);
  const mir::LocalId begins =
      DeclareLocal(frame, mir::BuildMachineWord(unit, block, 0));
  mir::Block begun;
  const mir::Builder in = block.Into(begun);
  AssignLocal(unit, in, begins, mir::BuildMachineWord(unit, in, 1));
  std::vector<mir::ExprId> owes{
      Allows(unit, block, allowed, support::kAssertionChecks)};
  if (!layout.calls) {
    owes.push_back(Allows(unit, block, allowed, layout.reports));
  }
  if (begin_matured.has_value()) {
    owes.push_back(block.ReadLocal(*begin_matured, bool_type));
  } else if (layout.steps_without_tick) {
    owes.push_back(
        block.ReadLocal(step.ticks.at(layout.clocks.front()), bool_type));
  }
  block.AppendIfThen(AllHold(unit, block, owes), std::move(begun));
  if (begin_matured.has_value()) {
    mir::Block unchecked;
    table.EndMatured(frame.WithBlock(&unchecked));
    const std::array left_out{
        block.ReadLocal(*begin_matured, bool_type),
        WordIs(unit, block, block.ReadLocal(begins, word_type), 0)};
    block.AppendIfThen(AllHold(unit, block, left_out), std::move(unchecked));
  }
  auto taken = table.Step(
      frame, step, begins, allowed,
      [&](const WalkFrame& each, std::uint64_t outcome) {
        return KeepActionForReactive(action, each, ArmOf(code, outcome), code);
      });
  if (!taken || !cells.in_flight.has_value()) return taken;
  const mir::LocalId in_flight = table.DeclareInFlight(frame);
  mir::Block tells;
  const WalkFrame telling = frame.WithBlock(&tells);
  telling.Builder().AppendStmt(
      mir::ExprStmt{
          .expr = telling.Builder().Add(BuildTriggerCallExpr(
              action.Owner(), telling.Builder(),
              AttemptsCellPlace(unit, telling, *cells.in_flight)))});
  block.AppendIfThen(
      WordsDiffer(
          unit, block, block.ReadLocal(in_flight, word_type),
          mir::BuildMachineWord(unit, block, 0)),
      std::move(tells));
  return {};
}

// Writes what `write` does where the attempts in flight at the last tick still
// are: a Kill since then ended them all (LRM 20.11).
auto UnlessKilled(
    ProcessLowerer& action, const WalkFrame& frame,
    hir::ControlledAssertionId control, const AttemptsCell& generation,
    const std::function<diag::Result<void>(const WalkFrame&)>& write)
    -> diag::Result<void> {
  const mir::CompilationUnit& unit = action.Owner().Unit();
  mir::Block settles;
  auto written = write(frame.WithBlock(&settles));
  if (!written) return written;
  mir::Builder block = frame.Builder();
  const mir::ExprId kept = KeptWord(unit, frame, generation);
  block.AppendIfThen(
      WordsEqual(unit, block, kept, GenerationNow(action, frame, control)),
      std::move(settles));
  return {};
}

// Has a static assertion checked at each tick of `clock`, its one, by what
// `write` writes, in that clock's process among `processes`. A function of its
// own holds the check, so the process stays as small as the count of its
// assertions however large each one is.
auto CheckAtEachTick(
    ProcessLowerer& action, const WalkFrame& ctor_frame,
    ClockingEventProcesses& processes, const hir::ClockingEvent& clock,
    const std::function<diag::Result<void>(const WalkFrame&)>& write)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  auto check = LowerOwnFunction(action.Owner(), ctor_frame, write);
  if (!check) return std::unexpected(std::move(check.error()));
  auto tick_or = processes.AtTick(action, clock);
  if (!tick_or) return std::unexpected(std::move(tick_or.error()));
  CallOwnFunction(
      unit, tick_or->WithSpan(ctor_frame.span),
      unit.AddClassCallable(
          ctor_frame.current_class.id, std::nullopt, *std::move(check)));
  return {};
}

auto TimeNow(const mir::CompilationUnit& unit, mir::Builder block)
    -> mir::ExprId {
  return block.Add(
      mir::MakeRuntimeCall(
          unit, block, mir::Direct{.target = support::BuiltinFn::kNow}, {},
          unit.builtins.machine_word));
}

// What a clock's cell has of a tick: that the property is yet to be taken
// through it, or that it was, in a pass of a time step that may have more.
constexpr std::uint64_t kTickTaken = 1;
constexpr std::uint64_t kTickHeard = 2;

// The clock `ticked` is the cell of has ticked.
void HearTick(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AttemptsCell& ticked) {
  KeepWord(
      unit, frame, ticked,
      mir::BuildMachineWord(unit, frame.Builder(), kTickHeard));
}

// Which clocks tick at the step the code of `frame` takes a property through,
// by what `cells` has heard of each. None does at the next until it is heard
// again, though each still has for as long as time does not move.
auto TakeStep(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AttemptsCells& cells) -> AttemptsStep {
  mir::Builder block = frame.Builder();
  const mir::TypeId bool_type = unit.builtins.machine_bool;
  const mir::TypeId word_type = unit.builtins.machine_word;
  AttemptsStep step;
  const mir::LocalId now = DeclareLocal(frame, TimeNow(unit, block));
  step.moved = DeclareLocal(
      frame, WordsDiffer(
                 unit, block, KeptWord(unit, frame, *cells.stepped_at),
                 block.ReadLocal(now, word_type)));
  KeepWord(unit, frame, *cells.stepped_at, block.ReadLocal(now, word_type));
  step.due = DeclareLocal(frame, mir::BuildMachineWord(unit, block, 0));
  for (const auto& [clock, cell] : cells.ticked) {
    const mir::LocalId ticks = DeclareLocal(
        frame, WordIs(unit, block, KeptWord(unit, frame, cell), kTickHeard));
    const std::array taken_now{
        WordIs(unit, block, KeptWord(unit, frame, cell), kTickTaken),
        BuildConditionNot(
            unit, block, block.ReadLocal(*step.moved, bool_type))};
    const mir::LocalId already =
        DeclareLocal(frame, AllHold(unit, block, taken_now));
    const std::array either{
        block.ReadLocal(ticks, bool_type), block.ReadLocal(already, bool_type)};
    const std::array stays{mir::SelectedValue{
        .selected = AnyHolds(unit, block, either),
        .value = mir::BuildMachineWord(unit, block, kTickTaken)}};
    KeepWord(
        unit, frame, cell,
        BuildSelectionChain(
            block, stays, mir::BuildMachineWord(unit, block, 0), word_type));
    step.ticks.emplace(clock, ticks);
    step.ticked_already.emplace(clock, already);
  }
  return step;
}

// Has `ask` ask for a step in the next time slot where something begins there
// at `step`, which reads its abort's condition then whether or not a clock
// ticks (LRM 16.12.14).
auto AskForNextStep(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AttemptsLayout& layout, const AttemptsStep& step,
    const std::function<diag::Result<void>(const WalkFrame&)>& ask)
    -> diag::Result<void> {
  if (!layout.aborts_between_ticks) return {};
  mir::Builder block = frame.Builder();
  mir::Block begins;
  auto asked = ask(frame.WithBlock(&begins));
  if (!asked) return asked;
  const mir::TypeId word_type = unit.builtins.machine_word;
  block.AppendIfThen(
      WordsDiffer(
          unit, block, block.ReadLocal(*step.due, word_type),
          mir::BuildMachineWord(unit, block, 0)),
      std::move(begins));
  return {};
}

// What has the attempts of an assertion taken through each time step that
// can change something of one, where that is not each tick of one clock. The
// clocks that tick in one pass of a region are each heard by a process of its
// own, in no order, and tick together (LRM 16.13.1), so each says it has, and
// the attempts are taken through the step once the pass is over.
class StepsOfAttempts {
 public:
  StepsOfAttempts(
      ProcessLowerer& action, const WalkFrame& ctor_frame,
      const AttemptsLayout& layout, const AttemptsCells& cells)
      : action_(&action),
        unit_(&action.Owner().Unit()),
        layout_(&layout),
        cells_(&cells),
        step_(unit_->TakeClassCallable(ctor_frame.current_class.id)),
        request_(unit_->TakeClassCallable(ctor_frame.current_class.id)) {
  }

  // States the function that takes the attempts through a step, by what `write`
  // writes, and the one that asks for it.
  auto State(
      const WalkFrame& ctor_frame,
      const std::function<
          diag::Result<void>(const WalkFrame&, const AttemptsStep&)>& write)
      -> diag::Result<void> {
    auto request = LowerOwnFunction(
        action_->Owner(), ctor_frame,
        [&](const WalkFrame& frame) { return WriteRequest(frame); });
    if (!request) return std::unexpected(std::move(request.error()));
    unit_->StateClassCallable(request_, std::nullopt, *std::move(request));
    // What a step reads is all taken before what it writes can end it.
    auto taken = LowerOwnFunction(
        action_->Owner(), ctor_frame,
        [&](const WalkFrame& frame) -> diag::Result<void> {
          mir::Builder block = frame.Builder();
          KeepWord(
              *unit_, frame, *cells_->step_due,
              mir::BuildMachineWord(*unit_, block, 0));
          const AttemptsStep step = TakeStep(*unit_, frame, *cells_);
          auto written = write(frame, step);
          if (!written) return written;
          return AskForNextStep(
              *unit_, frame, *layout_, step,
              [&](const WalkFrame& at) { return RequestAtNextStep(at); });
        });
    if (!taken) return std::unexpected(std::move(taken.error()));
    unit_->StateClassCallable(step_, std::nullopt, *std::move(taken));
    return {};
  }

  // Has each clock ask for a step in its process among `processes`.
  auto HearClocks(
      const WalkFrame& ctor_frame, ClockingEventProcesses& processes,
      const hir::PropertySpec& spec) const -> diag::Result<void> {
    for (const auto& [clock, ticked] : cells_->ticked) {
      auto tick = processes.AtTick(*action_, spec.clocks.Get(clock));
      if (!tick) return std::unexpected(std::move(tick.error()));
      const WalkFrame frame = tick->WithSpan(ctor_frame.span);
      HearTick(*unit_, frame, ticked);
      Request(frame);
    }
    return {};
  }

  // Asks for a step in the next time slot, once the clocks ticking there have
  // been told, where what changed in this one is first read (LRM 16.5.1).
  [[nodiscard]] auto RequestAtNextStep(const WalkFrame& frame) const
      -> diag::Result<void> {
    return KeepForRegion(
        action_->Owner(), frame, support::BuiltinFn::kNextObservedEffects,
        [&](const WalkFrame& later) -> diag::Result<void> {
          Request(later);
          return {};
        });
  }

  // Asks for a step once the pass running is over.
  void Request(const WalkFrame& frame) const {
    CallOwnFunction(*unit_, frame, request_);
  }

  // Takes the attempts through the step the run ends in, where they were last
  // through an earlier one.
  void ReachLastStep(const WalkFrame& frame) const {
    mir::Builder block = frame.Builder();
    mir::Block takes;
    CallOwnFunction(*unit_, frame.WithBlock(&takes), step_);
    block.AppendIfThen(
        WordsDiffer(
            *unit_, block, KeptWord(*unit_, frame, *cells_->stepped_at),
            TimeNow(*unit_, block)),
        std::move(takes));
  }

 private:
  [[nodiscard]] auto WriteRequest(const WalkFrame& frame) const
      -> diag::Result<void> {
    mir::Builder block = frame.Builder();
    mir::Block asks;
    const WalkFrame first = frame.WithBlock(&asks);
    KeepWord(
        *unit_, first, *cells_->step_due,
        mir::BuildMachineWord(*unit_, first.Builder(), 1));
    auto kept = KeepForRegion(
        action_->Owner(), first, support::BuiltinFn::kPassEndEffects,
        [&](const WalkFrame& after) -> diag::Result<void> {
          CallOwnFunction(*unit_, after, step_);
          return {};
        });
    if (!kept) return kept;
    block.AppendIfThen(
        WordIs(*unit_, block, KeptWord(*unit_, frame, *cells_->step_due), 0),
        std::move(asks));
    return {};
  }

  ProcessLowerer* action_;
  mir::CompilationUnit* unit_;
  const AttemptsLayout* layout_;
  const AttemptsCells* cells_;
  mir::CallableId step_;
  mir::CallableId request_;
};

// Checks the assertion of `code` by the code its property is laid out for as
// `layout`, over `cells`. `standing` and `activated` name where the statement
// stands.
auto CheckAttempts(
    ProcessLowerer& action, const WalkFrame& standing,
    const WalkFrame& activated, ClockingEventProcesses& processes,
    const AttemptCode& code, const AttemptsLayout& layout,
    const AttemptsCells& cells) -> diag::Result<AssertionCheckCode> {
  UnitLowerer& owner = action.Owner();
  const hir::ControlledAssertionId control = code.control;
  std::span<const SavedOperand> saved_operands;
  if (layout.matured.has_value()) saved_operands = layout.matured->saved;
  AssertionCheckCode check;
  AttemptsTable table(
      action, layout, cells,
      [&](const WalkFrame& frame, const hir::MatchItem& item) {
        return LowerMatchItemInto(
            action, frame, item, code.written_at, code.described);
      });
  const auto write_step = [&](const WalkFrame& frame,
                              const AttemptsStep& step) {
    return WriteTableStep(
        action, frame, control, code, layout, table, cells, step);
  };
  std::optional<StepsOfAttempts> steps;
  if (layout.steps_without_tick) {
    steps.emplace(action, standing, layout, cells);
    auto stated = steps->State(standing, write_step);
    if (!stated) return std::unexpected(std::move(stated.error()));
    auto heard = steps->HearClocks(standing, processes, *code.spec);
    if (!heard) return std::unexpected(std::move(heard.error()));
  } else {
    auto checked = CheckAtEachTick(
        action, standing, processes,
        code.spec->clocks.Get(layout.clocks.front()),
        [&](const WalkFrame& frame) {
          return write_step(frame, AttemptsStep{});
        });
    if (!checked) return std::unexpected(std::move(checked.error()));
  }
  // No attempt is in flight between two ticks.
  if (layout.answered_as_begun) return check;
  if (layout.matured.has_value()) {
    std::vector<mir::TypeId> saved_types;
    for (const SavedOperand& operand : saved_operands) {
      saved_types.push_back(
          owner.TranslateType(TypeOfSaved(action.HirBody(), operand)));
    }
    auto matures = LowerOwnFunctionOf(
        owner, standing, saved_types,
        [&](const WalkFrame& frame,
            std::span<const mir::LocalId> saved) -> diag::Result<void> {
          table.Mature(frame, saved);
          steps->Request(frame);
          return {};
        });
    if (!matures) return std::unexpected(std::move(matures.error()));
    check.matures = owner.Unit().AddClassCallable(
        standing.current_class.id, std::nullopt, *std::move(matures));
  }
  if (OutcomesAtTraceEnd(layout) != 0) {
    auto ended =
        RunAtTraceEnd(action, standing, activated, [&](const WalkFrame& frame) {
          if (steps.has_value()) steps->ReachLastStep(frame);
          // Its statements run at once, ahead of the design's `final`
          // procedures.
          return UnlessKilled(
              action, frame, control, *cells.generation,
              [&](const WalkFrame& in_flight) {
                return table.TraceEnd(
                    table.DeclareSaved(in_flight),
                    [&](const WalkFrame& each, std::uint64_t outcome) {
                      return LowerActionInto(
                          action, each, ArmOf(code, outcome), code.written_at,
                          code.described);
                    });
              });
        });
    if (!ended) return std::unexpected(std::move(ended.error()));
  }
  if (!code.spec->disable.has_value() && !layout.aborts_between_ticks) {
    return check;
  }
  const std::vector<hir::StaticPrefix> named = UnsavedReadBetweenTicks(
      action, *code.spec, layout.read_between_ticks, saved_operands);
  const auto end_disabled = [&](const WalkFrame& saved) {
    return EndDisabledAttempts(
        action, saved, code, layout, table, std::nullopt,
        [](const WalkFrame&) {});
  };
  // A disable condition that reads only storage its text names can change only
  // where some of it does.
  const auto at_each_change = [&](const WalkFrame& pass,
                                  mir::Builder) -> diag::Result<void> {
    mir::Builder block = pass.Builder();
    auto waited = BuildValueChangeWaitStmt(block, pass, action, named);
    if (!waited) return std::unexpected(std::move(waited.error()));
    block.AppendStmt(*std::move(waited));
    return end_disabled(table.DeclareSaved(pass));
  };
  // Any other condition is evaluated where an attempt is in flight, which is
  // where one is tested (LRM 16.12), and then waits for a change of what that
  // reached or for the step after which an attempt is.
  const auto at_each_evaluation =
      [&](const WalkFrame& pass,
          mir::Builder before_loop) -> diag::Result<void> {
    const mir::CompilationUnit& unit = owner.Unit();
    mir::Builder block = pass.Builder();
    const HeldRecollectingWait held = HoldRecollectingWait(
        unit, pass, before_loop, support::BuiltinFn::kWaitRecollectingCondition,
        1);
    const mir::LocalId report = held.reports.front();
    ReportCells(action, pass, report, named);
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeCallExpr(
                    mir::Direct{
                        .target = support::BuiltinFn::kEventOccurrences,
                        .receiver =
                            AttemptsCellPlace(unit, pass, *cells.in_flight)},
                    {block.ReadLocal(report, unit.builtins.access_report_ptr)},
                    unit.builtins.machine_int64))});
    auto tested = UnlessKilled(
        action, pass, control, *cells.generation,
        [&](const WalkFrame& unkilled) -> diag::Result<void> {
          const mir::LocalId in_flight = table.DeclareInFlight(unkilled);
          mir::Block tests;
          const WalkFrame testing = table.DeclareSaved(
              unkilled.WithBlock(&tests).WithEvaluationContext(
                  ReportingEvaluation{.report = report}));
          auto ended = end_disabled(testing);
          if (!ended) return ended;
          auto asked = table.TestAborts(
              testing, [&](const WalkFrame& at, hir::ExprId condition) {
                return AskWhereAbortHolds(
                    action, at, condition,
                    [&](const WalkFrame& holding) -> diag::Result<void> {
                      steps->Request(holding);
                      return {};
                    },
                    [&](const WalkFrame& holding) {
                      return steps->RequestAtNextStep(holding);
                    });
              });
          if (!asked) return asked;
          mir::Builder at = unkilled.Builder();
          at.AppendIfThen(
              WordsDiffer(
                  unit, at, at.ReadLocal(in_flight, unit.builtins.machine_word),
                  mir::BuildMachineWord(unit, at, 0)),
              std::move(tests));
          return {};
        });
    if (!tested) return tested;
    AppendStopAtReached(owner, block, held);
    return {};
  };
  auto watcher =
      layout.evaluates_between_ticks
          ? LowerBetweenTicksWatcher(action, standing, at_each_evaluation)
          : LowerBetweenTicksWatcher(action, standing, at_each_change);
  if (!watcher) return std::unexpected(std::move(watcher.error()));
  check.watcher = *std::move(watcher);
  return check;
}

// The one evaluation of a property a process waits on (LRM 16.17), kept in
// locals of the process and stepped by closures of it, which the wait calls. So
// it reads the process's variables as they are at each step (LRM 16.5.1).
class AwaitedProperty {
 public:
  // Declares what the evaluation keeps in `frame`'s block, ahead of the wait,
  // which calls code reading it for as long as it lasts.
  AwaitedProperty(
      ProcessLowerer& process, const WalkFrame& frame,
      const hir::ExpectStmt& expect, const AttemptsLayout& layout)
      : process_(&process),
        unit_(&process.Owner().Unit()),
        expect_(&expect),
        layout_(&layout),
        begun_(KeepNothingIn(frame, unit_->builtins.machine_word)),
        // An action control reaching the statement later leaves this one alone
        // (LRM 20.11).
        allowed_(KeepIn(
            frame, ReadAllowed(process, frame, expect.control),
            unit_->builtins.machine_word)),
        answer_(KeepNothingIn(frame, unit_->builtins.machine_word)) {
    if (layout.evaluates_between_ticks) {
      report_ = DeclareReport(
          *unit_, frame, support::BuiltinFn::kAccessReportForWaitedEvaluation);
    }
    KeepAttemptsCells(
        process.Owner(), process.HirBody(), expect.control, layout,
        [&](const AttemptsTableCell& of, mir::TypeId type) {
          const auto keep = [&] { cells_.Add(of, KeepNothingIn(frame, type)); };
          std::visit(
              Overloaded{
                  // The wait holds the table.
                  [&](const EvaluationTableCell& table) {
                    table_ = table;
                    table_type_ = type;
                  },
                  [&](const KeptValueCell&) { keep(); },
                  [&](const AttemptsGenerationCell&) { keep(); },
                  [&](const AttemptsTickedCell&) { keep(); },
                  [&](const AttemptsStepDueCell&) { keep(); },
                  [&](const AttemptsSteppedAtCell&) { keep(); },
                  [&](const AttemptsInFlightCell&) { keep(); }},
              of.of);
        });
  }

  // Has `wait` take the evaluation through its steps, by the code this writes.
  auto EvaluateBy(
      const WalkFrame& frame, const HeldWait& wait, source::SpanId span)
      -> diag::Result<void> {
    mir::Builder block = frame.Builder();
    wait_ =
        PointerIn(frame, block.LocalPlace(wait.local, wait.type), wait.type);
    const mir::TypeId table_pointer = mir::BorrowedPointerTo(
        unit_->types, table_type_, support::Mutability::kMutable);
    cells_.table = AttemptsCell{
        .at = DeclareSynthesizedLocal(
            process_->Owner(), frame,
            AskWait(
                frame, support::BuiltinFn::kPropertyEvaluationTable, {},
                table_pointer)),
        .type = table_type_};
    InstallEvaluationTable(
        *unit_, frame, AttemptsCellPlace(*unit_, frame, *cells_.table),
        table_type_, table_);
    const ProcedureDescription described = DescriptionOf(
        process_->HirBody().controlled_assertions.Get(expect_->control));
    AttemptsTable table(
        *process_, *layout_, cells_,
        [&](const WalkFrame& at, const hir::MatchItem& item) {
          return LowerMatchItemInto(*process_, at, item, span, described);
        });
    auto stepped = Bind(
        frame, support::BuiltinFn::kPropertyEvaluationBindStep,
        [&](const WalkFrame& at) { return WriteStep(at, table); });
    if (!stepped) return stepped;
    if (!expect_->spec.disable.has_value() && !layout_->aborts_between_ticks) {
      return {};
    }
    return Bind(
        frame, support::BuiltinFn::kPropertyEvaluationBindTest,
        [&](const WalkFrame& at) {
          return layout_->evaluates_between_ticks
                     ? WriteEvaluatedTest(at, table)
                     : WriteTest(at);
        });
  }

  // What the evaluation came to that is allowed a statement, a
  // `support::kAssertion*` bit or two that share theirs, and otherwise zero.
  [[nodiscard]] auto Answer(const WalkFrame& frame) const -> mir::ExprId {
    return KeptWord(*unit_, frame, answer_);
  }

 private:
  // A pointer to `place`, a `type`, in a local a closure can carry.
  [[nodiscard]] auto PointerIn(
      const WalkFrame& frame, mir::ExprId place, mir::TypeId type) const
      -> AttemptsCell {
    return AttemptsCell{
        .at = DeclareSynthesizedLocal(
            process_->Owner(), frame,
            frame.Builder().Add(
                mir::MakeAddressOfExpr(
                    place,
                    mir::BorrowedPointerTo(
                        unit_->types, type, support::Mutability::kMutable)))),
        .type = type};
  }

  // The local `held` of the frame, a `type`, as a cell.
  [[nodiscard]] auto KeepIn(
      const WalkFrame& frame, mir::LocalId held, mir::TypeId type) const
      -> AttemptsCell {
    return PointerIn(frame, frame.Builder().LocalPlace(held, type), type);
  }

  // A cell of `type` in the frame, holding nothing yet.
  [[nodiscard]] auto KeepNothingIn(
      const WalkFrame& frame, mir::TypeId type) const -> AttemptsCell {
    mir::Builder block = frame.Builder();
    return KeepIn(
        frame,
        DeclareLocal(
            frame, type == unit_->builtins.machine_word
                       ? mir::BuildMachineWord(*unit_, block, 0)
                       : block.Add(BuildDefaultValueExpr(*unit_, block, type))),
        type);
  }

  [[nodiscard]] auto AskWait(
      const WalkFrame& frame, support::BuiltinFn entry,
      std::vector<mir::ExprId> arguments, mir::TypeId type) const
      -> mir::ExprId {
    return frame.Builder().Add(
        mir::MakeCallExpr(
            mir::Direct{
                .target = entry,
                .receiver = AttemptsCellPlace(*unit_, frame, *wait_)},
            std::move(arguments), type));
  }

  void TellWait(
      const WalkFrame& frame, support::BuiltinFn entry,
      std::vector<mir::ExprId> arguments) const {
    frame.Builder().AppendStmt(
        mir::ExprStmt{
            .expr = AskWait(
                frame, entry, std::move(arguments),
                unit_->builtins.void_type)});
  }

  // Hands the wait, by `entry`, a closure doing what `write` writes in the
  // frame it is handed, of an evaluation that states what it reaches where the
  // wait is told what a test reached.
  [[nodiscard]] auto Bind(
      const WalkFrame& frame, support::BuiltinFn entry,
      const std::function<diag::Result<void>(const WalkFrame&)>& write) const
      -> diag::Result<void> {
    ClosureBuilder code(*unit_, frame, support::ClosureKind::kFn);
    RunDeferredBodyOnNoThread(process_->Owner(), frame, code);
    auto written = write(
        report_.has_value() ? ClosureFrameWithin(
                                  process_->Owner(), frame, code,
                                  ReportingEvaluation{.report = *report_})
                            : code.Frame());
    if (!written) return written;
    TellWait(
        frame, entry,
        {BuildKeptClosure(*unit_, frame.Builder(), code.BuildVoid())});
    return {};
  }

  // Ends the evaluation where the disable condition holds (LRM 16.12).
  [[nodiscard]] auto AbandonWhereDisabled(const WalkFrame& frame) const
      -> diag::Result<void> {
    if (!expect_->spec.disable.has_value()) return {};
    return EndWhereDisabled(
        *process_, frame, expect_->spec, [&](const WalkFrame& at) {
          TellWait(at, support::BuiltinFn::kPropertyEvaluationAbandon, {});
          at.Builder().AppendStmt(mir::ReturnStmt{.value = std::nullopt});
        });
  }

  // `testing` is the frame the conditions tested between ticks are evaluated in
  // once the step is over; the step itself states nothing it reaches.
  [[nodiscard]] auto WriteStep(const WalkFrame& testing, AttemptsTable& table)
      const -> diag::Result<void> {
    const WalkFrame frame =
        testing.WithEvaluationContext(PotentiallyEvaluated{});
    const mir::TypeId word_type = unit_->builtins.machine_word;
    const mir::TypeId bool_type = unit_->builtins.machine_bool;
    mir::Builder block = frame.Builder();
    AttemptsStep step;
    if (layout_->steps_without_tick) {
      for (std::size_t at = 0; at < layout_->clocks.size(); ++at) {
        mir::Block ticked;
        HearTick(
            *unit_, frame.WithBlock(&ticked),
            cells_.ticked.at(layout_->clocks[at]));
        block.AppendIfThen(
            AskWait(
                frame, support::BuiltinFn::kPropertyEvaluationTakeTick,
                {mir::BuildMachineWord(*unit_, block, at)}, bool_type),
            std::move(ticked));
      }
      step = TakeStep(*unit_, frame, cells_);
    }
    // The evaluation begins at the first tick of the leading clock (LRM 16.17),
    // and what comes before it is not its own.
    const mir::LocalId begins =
        DeclareLocal(frame, mir::BuildMachineWord(*unit_, block, 0));
    std::vector<mir::ExprId> starts{
        WordIs(*unit_, block, KeptWord(*unit_, frame, begun_), 0)};
    if (layout_->steps_without_tick) {
      starts.push_back(
          block.ReadLocal(step.ticks.at(layout_->clocks.front()), bool_type));
    }
    mir::Block begun;
    const WalkFrame starting = frame.WithBlock(&begun);
    AssignLocal(
        *unit_, starting.Builder(), begins,
        mir::BuildMachineWord(*unit_, starting.Builder(), 1));
    KeepWord(
        *unit_, starting, begun_,
        mir::BuildMachineWord(*unit_, starting.Builder(), 1));
    block.AppendIfThen(AllHold(*unit_, block, starts), std::move(begun));
    mir::Block not_begun;
    block.Into(not_begun).AppendStmt(mir::ReturnStmt{.value = std::nullopt});
    block.AppendIfThen(
        WordIs(*unit_, block, KeptWord(*unit_, frame, begun_), 0),
        std::move(not_begun));

    auto disabled = AbandonWhereDisabled(frame);
    if (!disabled) return disabled;
    const mir::LocalId allowed =
        DeclareLocal(frame, KeptWord(*unit_, frame, allowed_));
    auto taken = table.Step(
        table.DeclareSaved(frame), step, begins, allowed,
        [&](const WalkFrame& at, std::uint64_t outcome) -> diag::Result<void> {
          KeepWord(
              *unit_, at, answer_,
              mir::BuildMachineWord(*unit_, at.Builder(), outcome));
          return {};
        });
    if (!taken) return taken;
    auto asked = AskForNextStep(
        *unit_, frame, *layout_, step,
        [&](const WalkFrame& at) -> diag::Result<void> {
          TellWait(
              at, support::BuiltinFn::kPropertyEvaluationStepAtNextSlot, {});
          return {};
        });
    if (!asked) return asked;
    // The process goes on whether or not a statement is allowed for what the
    // evaluation came to.
    const mir::LocalId in_flight = table.DeclareInFlight(frame);
    mir::Block answered;
    TellWait(
        frame.WithBlock(&answered),
        support::BuiltinFn::kPropertyEvaluationAnswer, {});
    block.AppendIfThen(
        WordIs(*unit_, block, block.ReadLocal(in_flight, word_type), 0),
        std::move(answered));
    if (!layout_->evaluates_between_ticks) return {};
    mir::Block goes_on;
    auto tested = WriteEvaluatedTest(testing.WithBlock(&goes_on), table);
    if (!tested) return tested;
    block.AppendIfThen(
        WordsDiffer(
            *unit_, block, block.ReadLocal(in_flight, word_type),
            mir::BuildMachineWord(*unit_, block, 0)),
        std::move(goes_on));
    return {};
  }

  // Evaluates the conditions tested between ticks and has the wait watch what
  // that reached.
  [[nodiscard]] auto WriteEvaluatedTest(
      const WalkFrame& frame, AttemptsTable& table) const
      -> diag::Result<void> {
    const mir::LocalId report = *frame.ReportingTo();
    mir::Block tests;
    const WalkFrame testing = frame.WithBlock(&tests);
    ReportCells(
        *process_, testing, report,
        ReadBetweenTicks(expect_->spec, layout_->read_between_ticks));
    auto disabled = AbandonWhereDisabled(testing);
    if (!disabled) return disabled;
    const auto asks_by = [&](support::BuiltinFn entry) {
      return [this, entry](const WalkFrame& at) -> diag::Result<void> {
        TellWait(at, entry, {});
        return {};
      };
    };
    auto asked = table.TestAborts(
        testing, [&](const WalkFrame& at, hir::ExprId condition) {
          return AskWhereAbortHolds(
              *process_, at, condition,
              asks_by(support::BuiltinFn::kPropertyEvaluationStepInThisSlot),
              asks_by(support::BuiltinFn::kPropertyEvaluationStepAtNextSlot));
        });
    if (!asked) return asked;
    TellWait(
        testing, support::BuiltinFn::kPropertyEvaluationWatch,
        {testing.Builder().ReadLocal(
            report, unit_->builtins.access_report_ptr)});
    AppendLettingReportsGo(
        *unit_, frame.Builder(), std::array{report}, std::move(tests));
    return {};
  }

  // The disable condition may have come to hold, which ends an evaluation that
  // has begun (LRM 16.12).
  [[nodiscard]] auto WriteTest(const WalkFrame& frame) const
      -> diag::Result<void> {
    mir::Builder block = frame.Builder();
    mir::Block begun;
    auto disabled = AbandonWhereDisabled(frame.WithBlock(&begun));
    if (!disabled) return disabled;
    block.AppendIfThen(
        WordIs(*unit_, block, KeptWord(*unit_, frame, begun_), 1),
        std::move(begun));
    return {};
  }

  ProcessLowerer* process_;
  mir::CompilationUnit* unit_;
  const hir::ExpectStmt* expect_;
  const AttemptsLayout* layout_;
  // Whether it has begun, the outcomes allowed their statement, and the one it
  // came to that is.
  AttemptsCell begun_;
  AttemptsCell allowed_;
  AttemptsCell answer_;
  AttemptsCells cells_;
  EvaluationTableCell table_;
  mir::TypeId table_type_{};
  // The wait, once there is one.
  std::optional<AttemptsCell> wait_;
  // What a test of the conditions between ticks states what it reached in,
  // where only that tells what they read.
  std::optional<mir::LocalId> report_;
};

}  // namespace

auto AttemptsLayoutOf(
    const hir::CompilationUnit& unit, const hir::ProceduralBody& body,
    const hir::ConcurrentAssertion& assertion,
    std::optional<std::vector<SavedOperand>> saved)
    -> std::optional<AttemptsLayout> {
  const AssertionDispositions dispositions = DispositionsOf(assertion);
  const auto statement_of = [](const std::optional<hir::ActionStatement>& arm) {
    return arm.transform(
        [](const hir::ActionStatement& action) { return action.stmt; });
  };
  std::optional<ProceduralInstances> instances;
  if (saved.has_value()) {
    instances = ProceduralInstances{
        .saved = *std::move(saved),
        .pass = statement_of(dispositions.pass_stmt),
        .fail = statement_of(dispositions.fail_stmt)};
  }
  AttemptsLayout layout = LayOutAttempts(
      unit, body, *dispositions.spec, ActingOutcomes(body, dispositions),
      instances);
  // What is attached to a match runs whatever the attempt comes to (LRM 16.11).
  if (layout.reports == 0 && !layout.calls) return std::nullopt;
  return layout;
}

auto LowerConcurrentAssertion(
    StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& activate_frame, ClockingEventProcesses& processes,
    const StorageBringUp& bring_up, const DeclaredScopes& scopes,
    const StaticCellBindings& statics, const hir::ConcurrentAssertionDecl& decl)
    -> diag::Result<std::optional<mir::CallableCode>> {
  const diag::FailureContext at(decl.span);
  ProcessLowerer action(
      lowerer.Owner(), &lowerer, decl.action, std::nullopt, ctor_frame, scopes,
      statics);
  for (const StaticCellBinding& binding : statics) {
    BringUpStaticCell(action, decl.action, bring_up, binding);
  }
  // A static assertion is the statement reached at every tick of its leading
  // clock (LRM 16.14.5), and saves nothing, since nothing it reads is
  // automatic and it is queued nowhere.
  const AttemptsLayout* layout =
      AttemptsOf(action, hir::ControlOf(decl.assertion));
  if (layout == nullptr) return std::nullopt;
  // The statement stands in the block its label makes (LRM 9.3.5), so what it
  // reports and prints names that block (LRM 20.10, 21.2.1.5).
  const hir::FixedName& stands_in =
      action.Scopes().Get(decl.standing_scope).name;
  const AttemptCode code =
      AssertionAttemptCode(decl.action, decl.assertion, decl.span);
  auto checked = CheckAttempts(
      action, ctor_frame.WithScopeName(stands_in),
      activate_frame.WithScopeName(stands_in), processes, code, *layout,
      AttemptsCellsOf(statics, code.control));
  if (!checked) return std::unexpected(std::move(checked.error()));
  return std::move(checked->watcher);
}

auto LowerProceduralConcurrentAssertion(
    StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& activate_frame, ClockingEventProcesses& processes,
    const DeclaredScopes& scopes, const StaticCellBindings& statics,
    const hir::ProceduralBody& body, const hir::ConcurrentAssertion& assertion,
    source::SpanId span) -> diag::Result<AssertionCheckCode> {
  ProcessLowerer action(
      lowerer.Owner(), &lowerer, body, std::nullopt, ctor_frame, scopes,
      statics);
  const AttemptsLayout* layout = AttemptsOf(action, hir::ControlOf(assertion));
  if (layout == nullptr) return AssertionCheckCode{};
  const AttemptCode code = AssertionAttemptCode(body, assertion, span);
  // What it reports and prints names the block the statement stands in (LRM
  // 20.10, 21.2.1.5).
  const hir::FixedName& stands_in =
      action.Scopes().Get(ScopesAround(action, code.control).back()).name;
  return CheckAttempts(
      action, ctor_frame.WithScopeName(stands_in),
      activate_frame.WithScopeName(stands_in), processes, code, *layout,
      AttemptsCellsOf(statics, code.control));
}

auto LowerExpectStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::ExpectStmt& expect,
    source::SpanId span) -> diag::Result<mir::Stmt> {
  mir::CompilationUnit& unit = process.Owner().Unit();
  // The process goes on whichever way the property is answered (LRM 16.17), so
  // every outcome is told of. An expect reads the process's automatic variables
  // at their values as of the Observed region (LRM 16.5.1, 16.17), so it saves
  // nothing.
  const AttemptsLayout layout = LayOutAttempts(
      process.Owner().Hir(), process.HirBody(), expect.spec,
      support::kAssertionPasses | support::kAssertionFails, std::nullopt);

  // The wait decides each tick of a clock where it happens, and ends by a
  // failure in deciding one, so a clock whose occurrence only the waiting
  // process could decide has nothing to watch it.
  for (const hir::AssertionClockId clock : layout.clocks) {
    if (!ReadsStorageOrFails(
            process.HirExprs(), expect.spec.clocks.Get(clock).control)) {
      return diag::Fail(
          span, diag::DiagCode::kUnsupportedStatementForm,
          "an 'expect' whose clocking event calls a function or reads through "
          "a handle is not yet supported");
    }
  }

  // The scope holds what the evaluation keeps and the wait stepping it, so the
  // evaluation ends with it, however the process leaves (LRM 16.17).
  mir::Block scope;
  const WalkFrame inner = frame.WithBlock(&scope);
  mir::Builder scope_builder = inner.Builder();
  AwaitedProperty property(process, inner, expect, layout);
  // The leaves of every clock's event, and the number of the clock each is of.
  std::vector<ObservedLeaf> clock_leaves;
  std::vector<std::int64_t> clock_of_leaf;
  std::int64_t number = 0;
  for (const hir::AssertionClockId clock : layout.clocks) {
    auto leaves =
        BuildEventLeaves(process, inner, expect.spec.clocks.Get(clock).control);
    if (!leaves) return std::unexpected(std::move(leaves.error()));
    std::ranges::move(*leaves, std::back_inserter(clock_leaves));
    clock_of_leaf.resize(clock_leaves.size(), number++);
  }
  auto clocks = BuildTriggerArray(scope_builder, inner, process, clock_leaves);
  if (!clocks) return std::unexpected(std::move(clocks.error()));
  // Conditions whose evaluation alone tells what they read have the wait watch
  // that from the first evaluation of them on.
  auto between_ticks = BuildTriggerArray(
      scope_builder, inner, process,
      BuildValueChangeLeaves(
          unit, inner, scope_builder,
          layout.evaluates_between_ticks
              ? std::vector<hir::StaticPrefix>{}
              : ReadBetweenTicks(expect.spec, layout.read_between_ticks)));
  if (!between_ticks) return std::unexpected(std::move(between_ticks.error()));
  const mir::TypeId wait_type = mir::WaitBuiltBy(
      unit.types, support::BuiltinFn::kWaitOnPropertyEvaluation);
  const HeldWait wait{
      .local = DeclareLocal(
          inner,
          scope_builder.Add(
              mir::MakeRuntimeCall(
                  unit, scope_builder,
                  mir::Direct{
                      .target = support::BuiltinFn::kWaitOnPropertyEvaluation},
                  {*clocks, MachineIntArray(unit, scope_builder, clock_of_leaf),
                   *between_ticks},
                  wait_type))),
      .type = wait_type};
  auto evaluated = property.EvaluateBy(inner, wait, span);
  if (!evaluated) return std::unexpected(std::move(evaluated.error()));
  scope_builder.AppendStmt(BuildParkStmt(process.Owner(), scope_builder, wait));

  auto pass =
      HasRealArm(process.HirBody(), expect.pass_stmt)
          ? LowerStmtIntoChildScope(process, inner, expect.pass_stmt->stmt)
          : diag::Result<mir::Block>{mir::Block{}};
  if (!pass) return std::unexpected(std::move(pass.error()));
  diag::Result<mir::Block> fail = mir::Block{};
  if (!expect.fail_stmt.has_value()) {
    AppendSeverityTaskStmt(
        process.Owner().Unit(), inner.WithBlock(&*fail), support::kErrorReport,
        base::DiagMessage("expect failed"));
  } else if (HasRealArm(process.HirBody(), expect.fail_stmt)) {
    fail = LowerStmtIntoChildScope(process, inner, expect.fail_stmt->stmt);
  }
  if (!fail) return std::unexpected(std::move(fail.error()));
  // The process goes on whatever arm runs.
  mir::Block answered;
  mir::Builder answered_builder = scope_builder.Into(answered);
  answered_builder.AppendStmt(
      mir::IfStmt{
          .condition = WordIs(
              unit, answered_builder,
              property.Answer(inner.WithBlock(&answered)),
              support::kAssertionFails),
          .then_scope = answered_builder.AddScope(*std::move(fail)),
          .else_scope = answered_builder.AddScope(*std::move(pass))});
  scope_builder.AppendStmt(
      mir::IfStmt{
          .condition = WordsDiffer(
              unit, scope_builder, property.Answer(inner),
              mir::BuildMachineWord(unit, scope_builder, 0)),
          .then_scope = scope_builder.AddScope(std::move(answered)),
          .else_scope = std::nullopt});

  return mir::Stmt{
      .data =
          mir::BlockStmt{.scope = frame.Builder().AddScope(std::move(scope))}};
}

auto LowerProceduralConcurrentAssertionStmt(
    ProcessLowerer& process, WalkFrame frame,
    const hir::ConcurrentAssertion& assertion) -> diag::Result<mir::Stmt> {
  mir::CompilationUnit& unit = process.Owner().Unit();
  const hir::ProceduralBody& body = process.HirBody();
  const hir::ControlledAssertionId control = hir::ControlOf(assertion);
  const AttemptsLayout* layout = AttemptsOf(process, control);
  // Every read of one operand has one value, so its first stands for it.
  std::vector<hir::ExprId> operands;
  if (layout != nullptr) {
    for (const SavedOperand& operand : layout->matured->saved) {
      operands.push_back(operand.reads.front());
    }
  }

  // A pending instance that matures begins an attempt, with the values saved
  // here (LRM 16.14.6).
  mir::Block scope;
  const WalkFrame scope_frame = frame.WithBlock(&scope);
  mir::Builder scope_builder = scope_frame.Builder();
  auto saved = SaveValues(process, operands, scope_frame);
  if (!saved) return std::unexpected(std::move(saved.error()));
  ClosureBuilder instance(unit, scope_frame, support::ClosureKind::kFn);
  // It matures in the Observed region, where no process runs it.
  RunDeferredBodyOnNoThread(process.Owner(), scope_frame, instance);
  if (const std::optional<mir::CallableId> matures =
          process.MaturesBy(control)) {
    const WalkFrame matured = instance.Frame().WithBoundExprs(*saved);
    mir::Builder in = matured.Builder();
    std::vector<mir::ExprId> values;
    for (const hir::ExprId operand : operands) {
      auto value = process.LowerExpr(body.code.exprs.Get(operand), matured);
      if (!value) return std::unexpected(std::move(value.error()));
      values.push_back(in.Add(*std::move(value)));
    }
    in.AppendStmt(
        mir::ExprStmt{
            .expr = BuildOwnCallExpr(
                unit, matured, *matures, std::move(values),
                unit.builtins.void_type)});
  }

  // The control keeps it in the Observed region, on the condition that no
  // flush point, `disable` of its label or of the process, or Kill reaches it
  // first (LRM 16.14.6.2, 16.14.6.4, 20.11).
  mir::Expr keeper = BuildStaticStorageAddress(
      unit, scope_builder, scope_frame, process.ControlCellOf(control));
  scope_builder.AppendStmt(
      mir::ExprStmt{
          .expr = scope_builder.Add(BuildEmplacedClosure(
              unit, scope_frame, std::move(keeper), instance.BuildVoid()))});

  return mir::Stmt{
      .data =
          mir::BlockStmt{.scope = frame.Builder().AddScope(std::move(scope))}};
}

}  // namespace lyra::lowering::hir_to_mir

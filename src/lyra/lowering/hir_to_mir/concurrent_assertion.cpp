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
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/case_keyword.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/lowering/hir_to_mir/operand_walk.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/property_compiler.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/assertions.hpp"
#include "lyra/lowering/hir_to_mir/statement/assignment.hpp"
#include "lyra/lowering/hir_to_mir/statement/blocks.hpp"
#include "lyra/lowering/hir_to_mir/statement/flow.hpp"
#include "lyra/lowering/hir_to_mir/statement/timing.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_bring_up.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/switch_stmt.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/property_answer.hpp"
#include "lyra/support/property_program.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Visits every expression the statement `id` evaluates, its own and its
// children's, a variable's declaration assignment included.
void WalkStmt(const OperandWalk& walk, hir::StmtId id) {
  const hir::Stmt& stmt = walk.body->stmts.Get(id);
  if (const auto* declared = std::get_if<hir::VarDeclStmt>(&stmt.data)) {
    const std::optional<hir::ExprId> init =
        walk.body->procedural_vars.Get(declared->var).init;
    if (init.has_value()) walk(*init);
  }
  hir::ForEachExpr(stmt.data, walk.Evaluated());
  hir::ForEachChildStmt(
      stmt.data, [&](hir::StmtId child) { WalkStmt(walk, child); });
}

auto Word(mir::Builder block, mir::TypeId type, std::uint64_t value)
    -> mir::ExprId {
  return block.Add(
      mir::Expr{
          .data =
              mir::MachineIntLiteral{.value = static_cast<std::int64_t>(value)},
          .type = type});
}

// The two dispositions a concurrent assertion carries, read as what this
// lowering needs of them: an assert or assume owes the tool's own report where
// the source wrote no fail statement, and a coverage goal owes none (LRM
// 16.14.1, 16.14.3).
struct AssertionDispositions {
  const hir::PropertySpec* spec = nullptr;
  std::optional<hir::StmtId> pass_stmt;
  std::optional<hir::StmtId> fail_stmt;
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
  hir::StmtId stmt;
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
    return RunsStatements{.stmt = *dispositions.pass_stmt};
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
      return RunsStatements{.stmt = *dispositions.fail_stmt};
    }
    return RunsNothing{};
  }
  if (dispositions.reports_as.has_value()) {
    return RunsDefaultReport{.directive = *dispositions.reports_as};
  }
  return RunsNothing{};
}

// The outcomes whose arm runs something, as `support::kAssertion*` bits: a
// pass statement selected by a success, vacuous or not, and a failure's
// statement or report.
auto OutcomesWithStatement(
    const hir::ProceduralBody& body, const AssertionDispositions& dispositions)
    -> std::uint64_t {
  const auto runs_something = [](const ActionArm& arm) {
    return std::visit(
        Overloaded{
            [](const RunsStatements&) { return true; },
            [](const RunsDefaultReport&) { return true; },
            [](const RunsNothing&) { return false; }},
        arm);
  };
  std::uint64_t outcomes = 0;
  if (runs_something(PassArmOf(body, dispositions))) {
    outcomes |= support::kAssertionPassesVacuously |
                support::kAssertionPassesNonvacuously;
  }
  if (runs_something(FailArmOf(body, dispositions))) {
    outcomes |= support::kAssertionFails;
  }
  return outcomes;
}

// What a call on the storage holding an assertion's attempts, or on one of
// them, acts through, built in whichever block the call is made in.
using ReceiverBuilder = std::function<mir::ExprId(mir::Builder)>;

// Where an assertion's attempts lie, reached from `frame`'s object.
auto AttemptsAt(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const StaticCellBinding& attempts) -> ReceiverBuilder {
  return [&unit, &frame, &attempts](mir::Builder block) {
    const WalkFrame in = frame.WithBlock(&block.Body());
    return block.Add(BuildStaticStorageAccess(
        unit, in, attempts.home, attempts.cell_type, mir::EnclosingHops{}));
  };
}

// The program as the array of machine integers an entry reads it from.
auto ProgramArray(
    const mir::CompilationUnit& unit, mir::Builder block,
    std::span<const std::int64_t> program) -> mir::ExprId {
  std::vector<mir::ExprId> numbers;
  numbers.reserve(program.size());
  for (const std::int64_t number : program) {
    numbers.push_back(mir::BuildMachineIntLiteral(unit, block, number));
  }
  return mir::BuildMachineIntArray(unit, block, std::move(numbers));
}

// A machine boolean local of `frame`'s block holding whether `condition`
// holds, every expression it reads lowered into that frame. A Boolean holds
// where its value is true; a case item where its subject matches one of its
// labels as a case statement compares them (LRM 12.5), each label tried only
// where the ones before it did not match.
auto DeclareWhetherHolds(
    ProcessLowerer& action, const WalkFrame& frame,
    const PropertyCondition& condition) -> diag::Result<mir::LocalId> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  mir::Builder block = frame.Builder();
  const auto lowered = [&action](hir::ExprId expr) -> Evaluation {
    return [&action, expr](const WalkFrame& at) -> diag::Result<mir::ExprId> {
      auto value = action.LowerExpr(action.HirBody().exprs.Get(expr), at);
      if (!value) return std::unexpected(std::move(value.error()));
      return at.Builder().Add(*std::move(value));
    };
  };
  return std::visit(
      Overloaded{
          [&](const BooleanCondition& boolean) -> diag::Result<mir::LocalId> {
            const mir::LocalId held =
                DeclareLocal(frame, BuildMachineBool(unit, block, true));
            const std::array<Evaluation, 1> terms{lowered(boolean.expr)};
            auto assigned = AssignAllHoldInOrder(unit, frame, held, terms);
            if (!assigned) return std::unexpected(std::move(assigned.error()));
            return held;
          },
          [&](const CaseItemCondition& item) -> diag::Result<mir::LocalId> {
            auto subject = lowered(item.subject)(frame);
            if (!subject) return std::unexpected(std::move(subject.error()));
            const mir::TypeId subject_type = block.Get(*subject).type;
            const mir::LocalId subject_local = SnapshotExprToLocal(
                action.Owner(), frame, block, subject_type, *subject);
            std::vector<Evaluation> labels;
            labels.reserve(item.labels.size());
            for (const hir::ExprId label : item.labels) {
              labels.emplace_back(
                  [&,
                   label](const WalkFrame& tried) -> diag::Result<mir::ExprId> {
                    auto written = lowered(label)(tried);
                    if (!written) return written;
                    mir::Builder at = tried.Builder();
                    const mir::ExprId held_subject =
                        at.LocalPlace(subject_local, subject_type);
                    const mir::ExprId label_value =
                        OperandAtHandleType(unit, at, *written, subject_type);
                    return BuildCaseComparison(
                        unit, at, hir::CaseKeyword::kCase, held_subject,
                        label_value);
                  });
            }
            const mir::LocalId held =
                DeclareLocal(frame, BuildMachineBool(unit, block, false));
            auto assigned = AssignAnyHoldsInOrder(unit, frame, held, labels);
            if (!assigned) return std::unexpected(std::move(assigned.error()));
            return held;
          }},
      condition);
}

// Starts the statement `arm` an attempt's answer selects, as an execution of
// its own that may stop and resume (LRM 16.3, 16.14.1), from the attempt's
// closure being lowered into `frame`: a closure of it, which reads what the
// attempt saved as that closure does (LRM 16.14.6.1).
auto LowerActionStartInto(
    ProcessLowerer& action, const WalkFrame& frame, const ActionArm& arm,
    source::SpanId written_at) -> diag::Result<void> {
  if (std::holds_alternative<RunsNothing>(arm)) return {};
  mir::CompilationUnit& unit = action.Owner().Unit();
  ClosureBuilder body(unit, frame, support::ClosureKind::kFnOnce);
  const WalkFrame body_frame = body.Frame().WithRunsAsFunctionCall(false);
  auto appended = std::visit(
      Overloaded{
          [&](const RunsStatements& statements) -> diag::Result<void> {
            auto lowered = action.LowerStmt(
                action.HirBody().stmts.Get(statements.stmt), body_frame);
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
  mir::Builder block = frame.Builder();
  const mir::ExprId started = block.Add(body.BuildCallOnce());
  block.AppendStmt(
      mir::ExprStmt{
          .expr = BuildAssertionActionStart(
              action.Owner(), frame, started, written_at)});
  return {};
}

// What one attempt's closure answers where its assertion is evaluated against
// it (LRM 16.14.6): the property's compiled conditions, and the statements
// each outcome selects where the storage starts them -- an expect statement's
// process runs its own.
struct AttemptCode {
  const hir::PropertySpec* spec = nullptr;
  const CompiledProperty* compiled = nullptr;
  ActionArm pass;
  ActionArm fail;
  source::SpanId written_at;
};

// One item attached to a sequence's match, run where `frame` stands as the
// match ends (LRM 16.10, 16.11): an assignment or an increment of a local
// variable made there, or a subroutine call made in the Reactive region as an
// action block's statement is, what it is passed by value evaluated there.
auto LowerMatchItemInto(
    ProcessLowerer& action, const WalkFrame& frame, hir::ExprId item,
    source::SpanId written_at) -> diag::Result<void> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  const hir::ProceduralBody& body = action.HirBody();
  mir::Builder block = frame.Builder();
  const auto* call = std::get_if<hir::CallExpr>(
      &hir::IgnoreStaticMemberBase(body.exprs, item).data);
  if (call == nullptr) {
    auto made =
        LowerExprStmt(action, frame, std::nullopt, hir::ExprStmt{.expr = item});
    if (!made) return std::unexpected(std::move(made.error()));
    block.AppendStmt(*std::move(made));
    return {};
  }
  std::vector<hir::ExprId> operands;
  for (const std::optional<hir::ExprId>& argument : call->arguments) {
    if (argument.has_value()) operands.push_back(*argument);
  }
  const ArgumentsEvaluatedEarlier arguments{
      .operands = operands, .statement = &frame};
  ClosureBuilder deferred(unit, frame, support::ClosureKind::kFnOnce);
  auto made = LowerExprStmt(
      action,
      deferred.Frame()
          .WithRunsAsFunctionCall(false)
          .WithReadsAsOf(ReadsAsOf::kNow)
          .WithArgumentsEvaluatedEarlier(&arguments),
      std::nullopt, hir::ExprStmt{.expr = item});
  if (!made) return std::unexpected(std::move(made.error()));
  deferred.Body().AppendStmt(*std::move(made));
  const mir::ExprId started = block.Add(deferred.BuildCallOnce());
  block.AppendStmt(
      mir::ExprStmt{
          .expr = BuildAssertionActionStart(
              action.Owner(), frame, started, written_at)});
  return {};
}

// One local variable of the property (LRM 16.10) as an attempt's closure holds
// it: the variable its code reads and writes, and the value each context of
// the attempt gives it, kept from one call to the next by context number.
struct ContextLocal {
  hir::ProceduralVarId var;
  mir::TypeId type;
  BodyBindingRef by_context;
};

// The closure of one attempt, made where `frame` stands: the code of the
// attempt bound to what it was made with, called for each event its storage
// tells it of (`support::AttemptEvent`). A condition the engine asks of
// answers 1 where it holds, read as of the Preponed region of the time step
// (LRM 16.5.1); a disable test answers whether the disable condition holds
// (LRM 16.12); an outcome starts the statement it selects (LRM 16.14.1).
// `saved` is what a procedural assertion saved where its instance was queued
// (LRM 16.14.6.1), read where the source wrote it.
//
// Each thread and each instance of a property declaring local variables holds
// a copy of them of its own, a context the engine numbers (LRM 16.10). The
// closure keeps each context's values, as a coroutine frame keeps a local
// across a suspension. Before a condition or an action runs, the variables it
// reads take their values in the context the event names, and after an action
// the context keeps those it reads or sets, which hold whatever it wrote.
auto BuildAttemptClosure(
    ProcessLowerer& action, const WalkFrame& frame, const AttemptCode& code,
    std::span<const BoundExpr> saved) -> diag::Result<mir::Expr> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  const mir::TypeId word_type = unit.builtins.machine_word;
  const std::vector<hir::ProceduralVarId>& locals = code.compiled->locals;

  ClosureBuilder closure(
      unit, frame,
      locals.empty() ? support::ClosureKind::kFn
                     : support::ClosureKind::kFnMut);
  // The event, the condition or action it asks of, the context that acts on,
  // and the second context a copy, a comparison or a join names.
  const mir::LocalId event = closure.AddParam(word_type);
  const mir::LocalId asked_param = closure.AddParam(word_type);
  const mir::LocalId context_param = closure.AddParam(word_type);
  const mir::LocalId other_param = closure.AddParam(word_type);
  const WalkFrame body_frame = closure.Frame().WithBoundExprs(saved);
  mir::Builder body = body_frame.Builder();
  const mir::LocalId answer =
      DeclareLocal(body_frame, Word(body, word_type, 0));
  const auto asked = [&](mir::Builder block) {
    return block.ReadLocal(asked_param, word_type);
  };

  std::vector<ContextLocal> context_locals;
  context_locals.reserve(locals.size());
  for (const hir::ProceduralVarId var : locals) {
    auto declared = LowerVarDeclaration(action, body_frame, var);
    if (!declared) return std::unexpected(std::move(declared.error()));
    body.AppendStmt(*std::move(declared));
    const mir::TypeId type = action.Owner().TranslateType(
        action.HirBody().procedural_vars.Get(var).type);
    const mir::TypeId by_context_type = mir::AssociativeArrayOf(
        unit.types, mir::PositionType(unit.types), type);
    mir::Builder outer = frame.Builder();
    context_locals.push_back(
        ContextLocal{
            .var = var,
            .type = type,
            .by_context = SnapshotBindingIntoClosure(
                action.Owner(), frame, closure,
                outer.Add(
                    BuildDefaultValueExpr(unit, outer, by_context_type)))});
  }
  // The value `local` has in the context the parameter `which` names.
  const auto in_context = [&](mir::Builder block, const ContextLocal& local,
                              mir::LocalId which) {
    const mir::ExprId key = block.Add(
        mir::MakeBuiltinCall(
            unit, block.Body(), support::BuiltinFn::kIntegralFromInt,
            std::nullopt, {block.ReadLocal(which, word_type)},
            mir::PositionType(unit.types)));
    return AccessPath{
        .owner = block.Add(
            closure.Bindings().MakeBindingPlace(local.by_context, block)),
        .descent = {DescentStep{
            .to = StepToAssocElement{.key = key}, .part_type = local.type}}};
  };
  const auto variable = [&](mir::Builder block, const WalkFrame& at,
                            hir::ProceduralVarId var) {
    return AccessPath{
        .owner = block.Add(LowerProceduralVarRefExpr(action, at, var)),
        .descent = {}};
  };
  const auto store = [&](mir::Builder block, const AccessPath& to,
                         mir::ExprId value) {
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(BuildStoreExpr(unit, block, to, value))});
  };
  const auto context_local =
      [&](hir::ProceduralVarId var) -> const ContextLocal& {
    const auto local =
        std::ranges::find(context_locals, var, &ContextLocal::var);
    if (local == context_locals.end()) {
      throw InternalError(
          "BuildAttemptClosure: a local variable no context holds");
    }
    return *local;
  };
  // The variables `vars` take their values in the context `which` names.
  const auto take_context = [&](const WalkFrame& at, mir::LocalId which,
                                std::span<const hir::ProceduralVarId> vars) {
    mir::Builder block = at.Builder();
    for (const hir::ProceduralVarId var : vars) {
      const ContextLocal& local = context_local(var);
      store(
          block, variable(block, at, local.var),
          PathValue(unit, block, in_context(block, local, which)));
    }
  };
  // The context `which` names keeps the values of the variables `vars`.
  const auto keep_context = [&](const WalkFrame& at, mir::LocalId which,
                                std::span<const hir::ProceduralVarId> vars) {
    mir::Builder block = at.Builder();
    for (const hir::ProceduralVarId var : vars) {
      const ContextLocal& local = context_local(var);
      store(
          block, in_context(block, local, which),
          PathValue(unit, block, variable(block, at, local.var)));
    }
  };
  const auto answer_one = [&](mir::Builder block) {
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeAssignExpr(
                    unit.builtins, block.LocalPlace(answer, word_type),
                    Word(block, word_type, 1)))});
  };

  const ArmBody condition_asked =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    const WalkFrame at = in.WithBlock(&block);
    const auto& conditions = code.compiled->conditions;
    std::vector<ValueArm> arms;
    arms.reserve(conditions.size());
    for (const support::ConditionId condition : conditions.Ids()) {
      arms.push_back(
          ValueArm{
              .values = {condition.value},
              .body = [&, condition](
                          const WalkFrame& arm) -> diag::Result<mir::Block> {
                mir::Block read;
                const WalkFrame sampled =
                    arm.WithBlock(&read).WithReadsAsOf(ReadsAsOf::kPreponed);
                const CompiledCondition& asked_condition =
                    conditions.Get(condition);
                take_context(sampled, context_param, asked_condition.reads);
                auto held =
                    DeclareWhetherHolds(action, sampled, asked_condition.test);
                if (!held) return std::unexpected(std::move(held.error()));
                mir::Builder read_builder = sampled.Builder();
                mir::Block holds;
                answer_one(read_builder.Into(holds));
                read_builder.AppendIfThen(
                    read_builder.ReadLocal(*held, unit.builtins.machine_bool),
                    std::move(holds));
                return read;
              }});
    }
    auto dispatched =
        BuildValueSwitch(at, asked(at.Builder()), arms, std::nullopt);
    if (!dispatched) return std::unexpected(std::move(dispatched.error()));
    at.Builder().AppendStmt(*std::move(dispatched));
    return block;
  };
  const ArmBody disable_test =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    if (!code.spec->disable.has_value()) return block;
    const WalkFrame at = in.WithBlock(&block);
    auto condition = action.LowerExpr(
        action.HirBody().exprs.Get(code.spec->disable->condition), at);
    if (!condition) return std::unexpected(std::move(condition.error()));
    const mir::ExprId holds = ReduceToCondition(
        unit, at.Builder(), at.Builder().Add(*std::move(condition)));
    mir::Block held;
    answer_one(at.Builder().Into(held));
    at.Builder().AppendIfThen(holds, std::move(held));
    return block;
  };
  const auto outcome = [&](const ActionArm& arm) -> ArmBody {
    return [&](const WalkFrame& in) -> diag::Result<mir::Block> {
      mir::Block block;
      auto started = LowerActionStartInto(
          action, in.WithBlock(&block), arm, code.written_at);
      if (!started) return std::unexpected(std::move(started.error()));
      return block;
    };
  };
  const ArmBody action_asked =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    const WalkFrame at = in.WithBlock(&block);
    const auto& actions = code.compiled->actions;
    std::vector<ValueArm> arms;
    arms.reserve(actions.size());
    for (const support::ActionId asked_action : actions.Ids()) {
      arms.push_back(
          ValueArm{
              .values = {asked_action.value},
              .body = [&, asked_action](
                          const WalkFrame& arm) -> diag::Result<mir::Block> {
                mir::Block run;
                const WalkFrame sampled =
                    arm.WithBlock(&run).WithReadsAsOf(ReadsAsOf::kPreponed);
                const CompiledAction& asked_run = actions.Get(asked_action);
                // What the action writes is among what it reads or sets.
                std::vector<hir::ProceduralVarId> used;
                std::ranges::set_union(
                    asked_run.reads, asked_run.sets, std::back_inserter(used));
                auto ran = std::visit(
                    Overloaded{
                        // Every actual is read before any formal is set, so
                        // an actual reading a formal reads the value it had.
                        [&](const BindsArguments& bound) -> diag::Result<void> {
                          take_context(sampled, context_param, asked_run.reads);
                          mir::Builder binding = sampled.Builder();
                          std::vector<mir::LocalId> values;
                          values.reserve(bound.arguments.size());
                          for (const hir::LocalArgument& argument :
                               bound.arguments) {
                            auto value = action.LowerExpr(
                                action.HirBody().exprs.Get(argument.actual),
                                sampled);
                            if (!value) {
                              return std::unexpected(std::move(value.error()));
                            }
                            values.push_back(DeclareLocal(
                                sampled, binding.Add(*std::move(value))));
                          }
                          for (std::size_t i = 0; i < values.size(); ++i) {
                            const hir::ProceduralVarId formal =
                                bound.arguments[i].formal;
                            store(
                                binding, variable(binding, sampled, formal),
                                binding.ReadLocal(
                                    values[i],
                                    action.Owner().TranslateType(
                                        action.HirBody()
                                            .procedural_vars.Get(formal)
                                            .type)));
                          }
                          keep_context(sampled, context_param, used);
                          return {};
                        },
                        [&](const RunsItems& items) -> diag::Result<void> {
                          take_context(sampled, context_param, asked_run.reads);
                          for (const hir::ExprId item : items.items) {
                            auto item_ran = LowerMatchItemInto(
                                action, sampled, item, code.written_at);
                            if (!item_ran) return item_ran;
                          }
                          keep_context(sampled, context_param, used);
                          return {};
                        },
                        [&](const JoinsLocals& join) -> diag::Result<void> {
                          mir::Builder joined = sampled.Builder();
                          for (const hir::ProceduralVarId var : join.locals) {
                            const ContextLocal& local = context_local(var);
                            store(
                                joined,
                                in_context(joined, local, context_param),
                                PathValue(
                                    unit, joined,
                                    in_context(joined, local, other_param)));
                          }
                          return {};
                        }},
                    asked_run.run);
                if (!ran) return std::unexpected(std::move(ran.error()));
                return run;
              }});
    }
    auto dispatched =
        BuildValueSwitch(at, asked(at.Builder()), arms, std::nullopt);
    if (!dispatched) return std::unexpected(std::move(dispatched.error()));
    at.Builder().AppendStmt(*std::move(dispatched));
    return block;
  };
  // A context starts with each variable at its default (LRM 16.10), which is
  // what each call of the closure starts them at.
  const ArmBody context_start =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    keep_context(in.WithBlock(&block), context_param, locals);
    return block;
  };
  const ArmBody context_copy =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    const WalkFrame at = in.WithBlock(&block);
    take_context(at, other_param, locals);
    keep_context(at, context_param, locals);
    return block;
  };
  // Two contexts are one where each variable of the set of live ones the
  // engine names holds the same bits in both.
  const ArmBody context_same =
      [&](const WalkFrame& in) -> diag::Result<mir::Block> {
    mir::Block block;
    const WalkFrame at = in.WithBlock(&block);
    const auto& live_sets = code.compiled->live_sets;
    std::vector<ValueArm> arms;
    arms.reserve(live_sets.size());
    for (const support::LiveLocalsId live : live_sets.Ids()) {
      arms.push_back(
          ValueArm{
              .values = {live.value},
              .body = [&,
                       live](const WalkFrame& arm) -> diag::Result<mir::Block> {
                mir::Block compared;
                const WalkFrame within = arm.WithBlock(&compared);
                mir::Builder same = within.Builder();
                const mir::LocalId held =
                    DeclareLocal(within, BuildMachineBool(unit, same, true));
                std::vector<Evaluation> terms;
                const std::vector<hir::ProceduralVarId>& vars =
                    live_sets.Get(live);
                terms.reserve(vars.size());
                for (const hir::ProceduralVarId var : vars) {
                  const ContextLocal* local = &context_local(var);
                  terms.emplace_back(
                      [&, local](
                          const WalkFrame& term) -> diag::Result<mir::ExprId> {
                        mir::Builder b = term.Builder();
                        return BuildBitIdentity(
                            unit, b,
                            PathValue(
                                unit, b, in_context(b, *local, context_param)),
                            PathValue(
                                unit, b, in_context(b, *local, other_param)));
                      });
                }
                auto assigned = AssignAllHoldInOrder(unit, within, held, terms);
                if (!assigned) {
                  return std::unexpected(std::move(assigned.error()));
                }
                mir::Block holds;
                answer_one(same.Into(holds));
                same.AppendIfThen(
                    same.ReadLocal(held, unit.builtins.machine_bool),
                    std::move(holds));
                return compared;
              }});
    }
    auto dispatched =
        BuildValueSwitch(at, asked(at.Builder()), arms, std::nullopt);
    if (!dispatched) return std::unexpected(std::move(dispatched.error()));
    at.Builder().AppendStmt(*std::move(dispatched));
    return block;
  };
  // What each event the storage calls the closure for runs.
  const auto body_for = [&](support::AttemptEvent called) -> ArmBody {
    switch (called) {
      case support::AttemptEvent::kDisableTest:
        return disable_test;
      case support::AttemptEvent::kSucceeded:
        return outcome(code.pass);
      case support::AttemptEvent::kFailed:
        return outcome(code.fail);
      case support::AttemptEvent::kCondition:
        return condition_asked;
      case support::AttemptEvent::kAction:
        return action_asked;
      case support::AttemptEvent::kContextStart:
        return context_start;
      case support::AttemptEvent::kContextCopy:
        return context_copy;
      case support::AttemptEvent::kContextSame:
        return context_same;
    }
    throw InternalError("BuildAttemptClosure: unknown support::AttemptEvent");
  };
  std::vector<ValueArm> arms;
  for (const support::AttemptEvent called :
       {support::AttemptEvent::kDisableTest, support::AttemptEvent::kSucceeded,
        support::AttemptEvent::kFailed, support::AttemptEvent::kCondition,
        support::AttemptEvent::kAction, support::AttemptEvent::kContextStart,
        support::AttemptEvent::kContextCopy,
        support::AttemptEvent::kContextSame}) {
    arms.push_back(
        ValueArm{
            .values = {static_cast<std::int64_t>(called)},
            .body = body_for(called)});
  }
  auto dispatched = BuildValueSwitch(
      body_frame, body.ReadLocal(event, word_type), arms, std::nullopt);
  if (!dispatched) return std::unexpected(std::move(dispatched.error()));
  body.AppendStmt(*std::move(dispatched));
  return closure.Build(body.ReadLocal(answer, word_type));
}

// An attempt of `code` becoming due (LRM 16.14.5, 16.14.6), as a statement of
// `frame`'s block: its closure, reading `saved`, made in the attempts, which
// open it now or at the next tick of its clock.
auto AppendAttemptBecomingDue(
    ProcessLowerer& action, const WalkFrame& frame, const AttemptCode& code,
    std::span<const BoundExpr> saved, const StaticCellBinding& attempts)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  auto made = BuildAttemptClosure(action, frame, code, saved);
  if (!made) return std::unexpected(std::move(made.error()));
  mir::Builder block = frame.Builder();
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(BuildEmplacedClosure(
              unit, frame,
              BuildStaticStorageAddress(unit, block, frame, attempts),
              *std::move(made)))});
  return {};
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

// The process watching what the conditions an attempt tests between its ticks
// read. Each attempt's closure tests the disable condition, since it may read
// what the attempt saved; an abort condition is read from sampled values (LRM
// 16.12.14), so a change is first seen at the next time step.
auto LowerBetweenTicksWatcher(
    ProcessLowerer& action, const WalkFrame& ctor_frame,
    const StaticCellBinding& attempts, const hir::PropertySpec& spec,
    std::span<const hir::StaticPrefix> abort_sensitivity,
    std::span<const hir::ExprId> saved) -> diag::Result<mir::CallableCode> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  const mir::TypeId void_type = unit.builtins.void_type;

  mir::CallableCode code = mir::CallableCode::Defined(ctor_frame.span);
  CallableBindings bindings(unit, code);
  const mir::LocalId self_id = bindings.Declare(
      ReceiverOrigin{}, ctor_frame.current_class.cls->self_pointer_type);

  mir::Block body_block;
  const WalkFrame body_frame =
      ctor_frame.WithBindings(&bindings).WithBlock(&body_block);
  mir::Builder body_block_builder = body_frame.Builder();
  // An attempt reads its own saved copy of each variable it saved (LRM
  // 16.14.6.1), so a later change to the variable reaches no attempt; only the
  // rest of what the conditions read is watched.
  std::vector<hir::StaticPrefix> watched;
  for (const hir::StaticPrefix& static_prefix :
       ReadBetweenTicks(spec, abort_sensitivity)) {
    const auto* var = std::get_if<hir::ProceduralVarRef>(&static_prefix.cell);
    const bool is_saved =
        var != nullptr && std::ranges::any_of(saved, [&](hir::ExprId id) {
          return ProceduralVarRead(action.HirBody().exprs.Get(id)) == var->var;
        });
    if (!is_saved) watched.push_back(static_prefix);
  }
  auto waited =
      BuildValueChangeWaitStmt(body_block_builder, body_frame, action, watched);
  if (!waited) return std::unexpected(std::move(waited.error()));
  body_block_builder.AppendStmt(*std::move(waited));
  const auto tell = [&](support::BuiltinFn told) {
    body_block_builder.AppendStmt(
        mir::ExprStmt{
            .expr = body_block_builder.Add(
                mir::MakeCallExpr(
                    mir::Direct{
                        .target = told,
                        .receiver = AttemptsAt(
                            unit, body_frame, attempts)(body_block_builder)},
                    {}, void_type))});
  };
  if (spec.disable.has_value()) {
    tell(support::BuiltinFn::kEvaluationAttemptsTestDisable);
  }
  if (!abort_sensitivity.empty()) {
    tell(support::BuiltinFn::kEvaluationAttemptsAbortConditionChanged);
  }

  mir::Builder entry_builder(code.Body(), body_frame.span);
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

// The process of an assertion's leading clock. LRM 16.5 evaluates an assertion
// in the Observed region, so the process waits wherever any event wait waits
// and the tick goes to Observed as a deferred effect -- nothing in the engine
// learns what a concurrent assertion is. A static assertion is the statement
// reached at every tick of its clock (LRM 16.14.5), so where
// `matured_at_each_tick` is given, an attempt of that code matures at each
// tick, its closure made in the attempts.
auto LowerProcess(
    ProcessLowerer& action, const WalkFrame& ctor_frame,
    const hir::EventControl& clock, const StaticCellBinding& attempts,
    const std::optional<AttemptCode>& matured_at_each_tick)
    -> diag::Result<mir::CallableCode> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  const mir::TypeId void_type = unit.builtins.void_type;
  const mir::TypeId self_ptr_type =
      ctor_frame.current_class.cls->self_pointer_type;

  mir::CallableCode code = mir::CallableCode::Defined(ctor_frame.span);
  CallableBindings bindings(unit, code);
  const mir::LocalId self_id =
      bindings.Declare(ReceiverOrigin{}, self_ptr_type);

  mir::Block body_block;
  const WalkFrame body_frame = action.InRootScope(
      ctor_frame.WithBindings(&bindings).WithBlock(&body_block));
  mir::Builder body_block_builder = body_frame.Builder();

  // The clock's own expression lives in the assertion's body, beside the
  // Booleans the property reads, so it is that body's lowering that resolves
  // it.
  auto wait = BuildEventWaitStmt(action, body_frame, body_block_builder, clock);
  if (!wait) return std::unexpected(std::move(wait.error()));
  body_block_builder.AppendStmt(*std::move(wait));
  if (matured_at_each_tick.has_value()) {
    if (auto due = AppendAttemptBecomingDue(
            action, body_frame, *matured_at_each_tick, {}, attempts);
        !due) {
      return std::unexpected(std::move(due.error()));
    }
  }

  ClosureBuilder closure(unit, body_frame, support::ClosureKind::kFn);
  RunDeferredBodyOnNoThread(action.Owner(), body_frame, closure);
  closure.Body().AppendStmt(
      mir::ExprStmt{
          .expr = closure.Body().Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kEvaluationAttemptsTick,
                      .receiver = AttemptsAt(
                          unit, closure.Frame(), attempts)(closure.Body())},
                  {}, void_type))});

  mir::Expr keeper = BuildRegionEffectsCallExpr(
      action.Owner(), body_block_builder, support::BuiltinFn::kObservedEffects);
  const mir::ExprId kept = body_block_builder.Add(BuildEmplacedClosure(
      unit, body_frame, std::move(keeper), closure.BuildVoid()));
  body_block_builder.AppendStmt(mir::ExprStmt{.expr = kept});

  mir::Builder entry_builder(code.Body(), body_frame.span);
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

// LRM 16.14.6.1: what a procedural concurrent assertion saves where its
// statement is reached -- each read of an automatic variable of the procedure
// that its property, its disable condition or its action block makes, and
// each constant cast in any of them, as the value it makes rather than the
// variables under it. The attempt reads them as they were, every tick and in
// its action block, as a lambda's by-value captures are read.
//
// What it saves of is each automatic variable the scopes around the statement
// declare, from the body's root down to the scope declaring the statement's
// control, which is where the statement stands. A variable its action block
// declares lies in a scope below that and is its own.
auto SavedOperands(
    const ProcessLowerer& process, const hir::ConcurrentAssertion& assertion)
    -> std::vector<hir::ExprId> {
  const hir::ProceduralBody& body = process.HirBody();
  const AssertionDispositions dispositions = DispositionsOf(assertion);
  const auto& control = std::get<AssertionControlCell>(
      process.ControlCellOf(dispositions.control).of);
  const auto& scopes =
      process.EnclosingScopeLowerer().HirScope().procedural_scopes;
  std::vector<hir::ProceduralVarId> around;
  for (const hir::ProceduralScopeId id : control.within) {
    std::ranges::copy(scopes.Get(id).declarations, std::back_inserter(around));
  }
  std::vector<hir::ExprId> saved;
  const std::function<bool(hir::ExprId)> visit = [&](hir::ExprId id) {
    if (const auto* conversion =
            std::get_if<hir::ConversionExpr>(&body.exprs.Get(id).data);
        conversion != nullptr && IsConstCast(conversion->kind)) {
      saved.push_back(id);
      return false;
    }
    const std::optional<hir::ProceduralVarId> var =
        ProceduralVarRead(body.exprs.Get(id));
    if (var.has_value() && std::ranges::find(around, *var) != around.end()) {
      saved.push_back(id);
      return false;
    }
    return true;
  };
  const OperandWalk walk{.body = &body, .visit = &visit};
  walk.Evaluated().ThroughProperty(dispositions.spec->body);
  if (dispositions.spec->disable.has_value()) {
    walk(dispositions.spec->disable->condition);
  }
  for (const std::optional<hir::StmtId>& arm :
       {dispositions.pass_stmt, dispositions.fail_stmt}) {
    if (arm.has_value()) WalkStmt(walk, *arm);
  }
  return saved;
}

// What every lowering of one assertion statement reads of it: the property
// compiled, and what a procedural one saves.
struct AnalyzedAssertion {
  AssertionDispositions dispositions;
  std::vector<hir::ExprId> saved;
  CompiledProperty compiled;
};

auto AnalyzeAssertion(
    const hir::ProceduralBody& body, const hir::ConcurrentAssertion& assertion,
    std::vector<hir::ExprId> saved) -> AnalyzedAssertion {
  const AssertionDispositions dispositions = DispositionsOf(assertion);
  CompiledProperty compiled = CompileProperty(body, *dispositions.spec, saved);
  return AnalyzedAssertion{
      .dispositions = dispositions,
      .saved = std::move(saved),
      .compiled = std::move(compiled)};
}

// The same for an assertion a procedure holds as a statement, which saves what
// it reads of the procedure's automatics and its constant casts (LRM
// 16.14.6.1). It is a function of the statement alone, so the scope's
// machinery and the statement, which each ask, are given one answer.
auto AnalyzeProceduralAssertion(
    const ProcessLowerer& process, const hir::ConcurrentAssertion& assertion)
    -> AnalyzedAssertion {
  return AnalyzeAssertion(
      process.HirBody(), assertion, SavedOperands(process, assertion));
}

// The code of each attempt of an installed assertion, which starts the
// statement its outcome selects.
auto InstalledAttemptCode(
    const hir::ProceduralBody& body, const AnalyzedAssertion& analyzed,
    source::SpanId written_at) -> AttemptCode {
  return AttemptCode{
      .spec = analyzed.dispositions.spec,
      .compiled = &analyzed.compiled,
      .pass = PassArmOf(body, analyzed.dispositions),
      .fail = FailArmOf(body, analyzed.dispositions),
      .written_at = written_at};
}

// The machinery of one assertion, from the body its expressions are written
// in, each callable declared by the class the construction `ctor_frame` builds:
// its clock's process, and where the source wrote `disable iff` or an
// asynchronous abort the process watching what those conditions read. A static
// assertion's process makes the closure of each attempt it begins.
auto LowerMachinery(
    ProcessLowerer& action, const WalkFrame& ctor_frame,
    const AnalyzedAssertion& analyzed,
    const std::optional<AttemptCode>& matured_at_each_tick)
    -> diag::Result<InstalledConcurrentAssertion> {
  const AssertionDispositions& dispositions = analyzed.dispositions;
  const StaticCellBinding& attempts =
      action.AttemptsCellOf(dispositions.control);

  auto process = LowerProcess(
      action, ctor_frame, dispositions.spec->clock, attempts,
      matured_at_each_tick);
  if (!process) return std::unexpected(std::move(process.error()));
  mir::CompilationUnit& unit = action.Owner().Unit();
  const mir::ClassId owner = ctor_frame.current_class.id;
  std::vector<mir::CallableId> processes;
  processes.push_back(
      unit.AddClassCallable(owner, std::nullopt, *std::move(process)));
  if (dispositions.spec->disable.has_value() ||
      !analyzed.compiled.abort_sensitivity.empty()) {
    auto watcher = LowerBetweenTicksWatcher(
        action, ctor_frame, attempts, *dispositions.spec,
        analyzed.compiled.abort_sensitivity, analyzed.saved);
    if (!watcher) return std::unexpected(std::move(watcher.error()));
    processes.push_back(
        unit.AddClassCallable(owner, std::nullopt, *std::move(watcher)));
  }

  return InstalledConcurrentAssertion{
      .processes = std::move(processes),
      .program = support::EncodePropertyProgram(analyzed.compiled.program),
      .control = action.ControlCellOf(dispositions.control),
      .outcomes_with_statement =
          OutcomesWithStatement(action.HirBody(), dispositions),
      .attempts = attempts};
}

}  // namespace

auto LowerConcurrentAssertion(
    StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const StorageBringUp& bring_up, const DeclaredScopes& scopes,
    const StaticCellBindings& statics, const hir::ConcurrentAssertionDecl& decl)
    -> diag::Result<InstalledConcurrentAssertion> {
  ProcessLowerer action(
      lowerer.Owner(), &lowerer, decl.action, std::nullopt, ctor_frame, scopes,
      statics);
  // A static assertion is the statement reached at every tick of its leading
  // clock (LRM 16.14.5), and saves nothing, since nothing it reads is
  // automatic and it is queued nowhere.
  const AnalyzedAssertion analyzed =
      AnalyzeAssertion(decl.action, decl.assertion, {});
  auto built = LowerMachinery(
      action, ctor_frame, analyzed,
      InstalledAttemptCode(decl.action, analyzed, decl.span));
  if (!built) return std::unexpected(std::move(built.error()));

  for (const StaticCellBinding& binding : statics) {
    BringUpStaticCell(action, decl.action, bring_up, binding);
  }
  return built;
}

auto LowerProceduralConcurrentAssertion(
    StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const DeclaredScopes& scopes, const StaticCellBindings& statics,
    const hir::ProceduralBody& body, const hir::ConcurrentAssertion& assertion)
    -> diag::Result<InstalledConcurrentAssertion> {
  ProcessLowerer action(
      lowerer.Owner(), &lowerer, body, std::nullopt, ctor_frame, scopes,
      statics);
  const AnalyzedAssertion analyzed =
      AnalyzeProceduralAssertion(action, assertion);
  return LowerMachinery(action, ctor_frame, analyzed, std::nullopt);
}

auto LowerExpectStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::ExpectStmt& expect, source::SpanId span)
    -> diag::Result<mir::Stmt> {
  mir::CompilationUnit& unit = process.Owner().Unit();
  const mir::TypeId word_type = unit.builtins.machine_word;
  const mir::TypeId void_type = unit.builtins.void_type;
  // An expect reads the process's automatic variables at their values as of
  // the Observed region (LRM 16.5.1, 16.17), so it saves nothing.
  const CompiledProperty compiled =
      CompileProperty(process.HirBody(), expect.spec, {});

  // The wait decides each tick of the clock where it happens, so a clock whose
  // occurrence only the waiting process could decide has nothing to watch it.
  if (!ChangeDecides(process.HirBody().exprs, expect.spec.clock)) {
    return diag::Fail(
        span, diag::DiagCode::kUnsupportedStatementForm,
        "an 'expect' whose clocking event calls a function or reads through a "
        "handle is not yet supported");
  }

  // The wait watches the clock and what the conditions tested between ticks
  // read, and holds the one attempt, so the evaluation ends with the scope the
  // wait is a local of, however the process leaves it (LRM 16.17).
  mir::Block scope;
  const WalkFrame inner = frame.WithBlock(&scope);
  mir::Builder scope_builder = inner.Builder();
  auto clock_leaves = BuildEventLeaves(process, inner, expect.spec.clock);
  if (!clock_leaves) return std::unexpected(std::move(clock_leaves.error()));
  auto clock = BuildTriggerArray(scope_builder, inner, process, *clock_leaves);
  if (!clock) return std::unexpected(std::move(clock.error()));
  auto between_ticks = BuildTriggerArray(
      scope_builder, inner, process,
      BuildValueChangeLeaves(
          unit, inner, scope_builder,
          ReadBetweenTicks(expect.spec, compiled.abort_sensitivity)));
  if (!between_ticks) return std::unexpected(std::move(between_ticks.error()));
  const mir::TypeId wait_type = mir::WaitBuiltBy(
      unit.types, support::BuiltinFn::kWaitOnPropertyEvaluation);
  const HeldWait wait{
      .local = DeclareLocal(
          inner,
          scope_builder.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kWaitOnPropertyEvaluation},
                  {scope_builder.Add(
                       BuildCurrentRuntimeCallExpr(process.Owner().Unit())),
                   *clock, *between_ticks,
                   ProgramArray(
                       unit, scope_builder,
                       support::EncodePropertyProgram(compiled.program)),
                   scope_builder.Add(BuildStaticStorageAddress(
                       unit, scope_builder, inner,
                       process.ControlCellOf(expect.control)))},
                  wait_type))),
      .type = wait_type};

  const mir::TypeId attempts_type =
      mir::LibraryTypeOf(unit.types, support::LibraryDecl::kEvaluationAttempts);
  const mir::TypeId attempts_pointer = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = attempts_type,
          .ownership = mir::PointerOwnership::kBorrowed}});
  // The attempts the wait holds, which stay where they are for as long as the
  // wait does, so they are looked up once.
  const mir::LocalId attempts_held = DeclareLocal(
      inner,
      scope_builder.Add(
          mir::MakeCallExpr(
              mir::Direct{
                  .target = support::BuiltinFn::kAttemptsOf,
                  .receiver = scope_builder.LocalPlace(wait.local, wait.type)},
              {}, attempts_pointer)));
  const ReceiverBuilder attempts = [&unit, attempts_type, attempts_pointer,
                                    attempts_held](mir::Builder block) {
    return block.Deref(
        unit.types, block.ReadLocal(attempts_held, attempts_pointer),
        attempts_type);
  };

  // The attempt's closure is code of this body and reads its frame -- what an
  // automatic variable or a `ref` formal holds when the Observed region
  // evaluates is what the property reads (LRM 16.5.1). The wait holds it and
  // is a local of the frame it reads, so it never runs once what it reads is
  // gone.
  auto made = BuildAttemptClosure(
      process, inner,
      AttemptCode{
          .spec = &expect.spec,
          .compiled = &compiled,
          .pass = RunsNothing{},
          .fail = RunsNothing{},
          .written_at = span},
      {});
  if (!made) return std::unexpected(std::move(made.error()));
  const mir::ExprId attempt_closure =
      BuildKeptClosure(unit, scope_builder, *std::move(made));

  // The first evaluation is at the next tick of the clock (LRM 16.17), which
  // only the wait just made hears.
  scope_builder.AppendStmt(
      mir::ExprStmt{
          .expr = scope_builder.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kBindPropertyEvaluation,
                      .receiver =
                          scope_builder.LocalPlace(wait.local, wait.type)},
                  {attempt_closure}, void_type))});
  scope_builder.AppendStmt(BuildParkStmt(process.Owner(), scope_builder, wait));

  const auto answer_is = [&](mir::Builder block,
                             support::AttemptAnswer answer) {
    const mir::ExprId lhs = block.Add(
        mir::MakeCallExpr(
            mir::Direct{
                .target = support::BuiltinFn::kEvaluationAttemptsAnswer,
                .receiver = attempts(block)},
            {}, word_type));
    const mir::ExprId rhs =
        Word(block, word_type, static_cast<std::uint64_t>(answer));
    return block.Add(
        mir::MakeBinary(
            unit, block.Body(), mir::BinaryOp::kEquality, lhs, rhs,
            unit.builtins.machine_bool));
  };
  auto pass = HasRealArm(process.HirBody(), expect.pass_stmt)
                  ? LowerStmtIntoChildScope(process, inner, *expect.pass_stmt)
                  : diag::Result<mir::Block>{mir::Block{}};
  if (!pass) return std::unexpected(std::move(pass.error()));
  diag::Result<mir::Block> fail = mir::Block{};
  if (!expect.fail_stmt.has_value()) {
    AppendSeverityTaskStmt(
        process.Owner().Unit(), inner.WithBlock(&*fail), support::kErrorReport,
        base::DiagMessage("expect failed"));
  } else if (HasRealArm(process.HirBody(), expect.fail_stmt)) {
    fail = LowerStmtIntoChildScope(process, inner, *expect.fail_stmt);
  }
  if (!fail) return std::unexpected(std::move(fail.error()));
  // The process goes on whatever arm runs, and the arm runs where the control
  // allowed it when the expect began (LRM 20.11).
  mir::Block answered;
  mir::Builder answered_builder = scope_builder.Into(answered);
  answered_builder.AppendStmt(
      mir::IfStmt{
          .condition =
              answer_is(answered_builder, support::AttemptAnswer::kFails),
          .then_scope = answered_builder.AddScope(*std::move(fail)),
          .else_scope = answered_builder.AddScope(*std::move(pass))});
  scope_builder.AppendStmt(
      mir::IfStmt{
          .condition = scope_builder.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target =
                          support::BuiltinFn::kEvaluationAttemptsActionRuns,
                      .receiver = attempts(scope_builder)},
                  {}, unit.builtins.machine_bool)),
          .then_scope = scope_builder.AddScope(std::move(answered)),
          .else_scope = std::nullopt});

  return mir::Stmt{
      .label = std::move(label),
      .data =
          mir::BlockStmt{.scope = frame.Builder().AddScope(std::move(scope))}};
}

void AppendConcurrentAssertionInstall(
    const StructuralScopeLowerer& lowerer, const WalkFrame& activate_frame,
    const InstalledConcurrentAssertion& installed) {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = activate_frame.Builder();
  const mir::ExprId attempts =
      AttemptsAt(unit, activate_frame, installed.attempts)(block);
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kEvaluationAttemptsInstall,
                      .receiver = attempts},
                  {block.Add(
                       BuildCurrentRuntimeCallExpr(lowerer.Owner().Unit())),
                   ProgramArray(unit, block, installed.program),
                   block.Add(BuildStaticStorageAddress(
                       unit, block, activate_frame, installed.control)),
                   Word(
                       block, unit.builtins.machine_word,
                       installed.outcomes_with_statement)},
                  unit.builtins.void_type))});
}

auto LowerProceduralConcurrentAssertionStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::ConcurrentAssertion& assertion, source::SpanId span)
    -> diag::Result<mir::Stmt> {
  mir::CompilationUnit& unit = process.Owner().Unit();
  const hir::ProceduralBody& body = process.HirBody();
  const AnalyzedAssertion analyzed =
      AnalyzeProceduralAssertion(process, assertion);
  const AssertionDispositions& dispositions = analyzed.dispositions;

  // A pending instance that matures begins an attempt (LRM 16.14.6): its
  // closure, made in the attempts, reading the values saved here.
  mir::Block scope;
  const WalkFrame scope_frame = frame.WithBlock(&scope);
  mir::Builder scope_builder = scope_frame.Builder();
  auto saved = process.SaveValues(analyzed.saved, scope_frame);
  if (!saved) return std::unexpected(std::move(saved.error()));
  ClosureBuilder instance(unit, scope_frame, support::ClosureKind::kFn);
  // It matures in the Observed region, where no process runs it.
  RunDeferredBodyOnNoThread(process.Owner(), scope_frame, instance);
  if (auto due = AppendAttemptBecomingDue(
          process, instance.Frame(), InstalledAttemptCode(body, analyzed, span),
          *saved, process.AttemptsCellOf(dispositions.control));
      !due) {
    return std::unexpected(std::move(due.error()));
  }

  // The control keeps it in the Observed region, on the condition that no
  // flush point, `disable` of its label or of the process, or Kill reaches it
  // first (LRM 16.14.6.2, 16.14.6.4, 20.11).
  mir::Expr keeper = BuildStaticStorageAddress(
      unit, scope_builder, scope_frame,
      process.ControlCellOf(dispositions.control));
  scope_builder.AppendStmt(
      mir::ExprStmt{
          .expr = scope_builder.Add(BuildEmplacedClosure(
              unit, scope_frame, std::move(keeper), instance.BuildVoid()))});

  return mir::Stmt{
      .label = std::move(label),
      .data =
          mir::BlockStmt{.scope = frame.Builder().AddScope(std::move(scope))}};
}

}  // namespace lyra::lowering::hir_to_mir

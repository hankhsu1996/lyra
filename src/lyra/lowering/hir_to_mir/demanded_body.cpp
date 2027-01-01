#include "lyra/lowering/hir_to_mir/demanded_body.hpp"

#include <expected>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/demanded_reads.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/assignment.hpp"
#include "lyra/lowering/hir_to_mir/statement/blocks.hpp"
#include "lyra/lowering/hir_to_mir/statement/branches.hpp"
#include "lyra/lowering/hir_to_mir/statement/flow.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/waits_on_every_input.hpp"

namespace lyra::lowering::hir_to_mir {

using support::WaitsOnEveryInput;

namespace {

auto CellsWritten(const hir::AccessSummary& summary)
    -> std::vector<hir::PrefixCell> {
  std::vector<hir::PrefixCell> cells;
  cells.reserve(summary.writes.size());
  for (const hir::WrittenPart& written : summary.writes) {
    cells.push_back(written.prefix.cell);
  }
  return cells;
}

// What an assignment writes where that is a variable the body declares, and
// whether it writes the whole of it.
struct VariableWritten {
  hir::ProceduralVarId var;
  bool whole = false;
};

auto VariableWrittenBy(const ProcessLowerer& process, hir::ExprId target)
    -> std::optional<VariableWritten> {
  const hir::Place place = hir::PlaceOf(process.HirExprs(), target);
  const std::optional<hir::PrefixCell> cell =
      CellNamedWhole(process.HirExprs().Get(place.base));
  if (!cell.has_value()) return std::nullopt;
  const auto* named = std::get_if<hir::ProceduralVarRef>(&*cell);
  if (named == nullptr) return std::nullopt;
  return VariableWritten{.var = named->var, .whole = place.projections.empty()};
}

// Whether the target `target` joins names among which this body cannot tell
// what to ask: one that is a variable the body declares, which the body would
// both write and be asked about, or the parts of a stream, which are located
// only as the ones before them are filled (LRM 11.4.14.4).
auto JoinsWhatCannotBeAsked(const ProcessLowerer& process, hir::ExprId target)
    -> bool {
  const hir::Expr& node = process.HirExprs().Get(target);
  if (!IsJoin(process, node)) return false;
  if (std::holds_alternative<hir::StreamingConcatExpr>(node.data)) return true;
  bool found = false;
  const auto operand = [&](hir::ExprId named) {
    found = found || VariableWrittenBy(process, named).has_value() ||
            JoinsWhatCannotBeAsked(process, named);
  };
  hir::ForEachOperand(
      node.data, hir::EvaluatedOperands<decltype(operand)>{
                     .trees = process.HirBody().Trees(), .visit = &operand});
  return found;
}

}  // namespace

DemandedBody::DemandedBody(
    ProcessLowerer& process, std::vector<ListedRead> listed,
    const hir::AccessSummary& summary, hir::StmtId from)
    : process_(&process),
      reads_(
          process, process.HirBody().Trees(), std::move(listed),
          CellsWritten(summary)),
      from_(from) {
}

auto DemandedBody::Of(
    ProcessLowerer& process, std::vector<ListedRead> listed,
    const hir::AccessSummary& summary, hir::StmtId from)
    -> std::expected<DemandedBody, WaitsOnEveryInput> {
  DemandedBody body(process, std::move(listed), summary, from);
  if (!body.reads_.ListsAWhole()) {
    return std::unexpected(WaitsOnEveryInput::kWaitsOnPartsAlone);
  }
  if (const Unread why = body.WhyUnread(from)) return std::unexpected(*why);
  if (!body.leaves_any_out_) {
    return std::unexpected(WaitsOnEveryInput::kEveryInputCounts);
  }
  return body;
}

auto DemandedBody::Append(const WalkFrame& frame, mir::LocalId answer)
    -> diag::Result<void> {
  answer_ = answer;
  auto lowered =
      process_->LowerStmt(process_->HirBody().stmts.Get(from_), frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  frame.Builder().AppendStmt(*std::move(lowered));
  return {};
}

auto DemandedBody::WhyValueUnread(hir::ExprId expr) -> Unread {
  if (const Unread why = reads_.WhyUnread(expr)) return why;
  leaves_any_out_ = leaves_any_out_ || reads_.MayLeaveAnyOut(expr);
  return std::nullopt;
}

auto DemandedBody::WhyConditionsUnread(
    const std::vector<hir::ConditionClause>& conditions) -> Unread {
  leaves_any_out_ = true;
  for (const hir::ConditionClause& clause : conditions) {
    if (clause.pattern.has_value()) {
      return WaitsOnEveryInput::kHoldsAnUnreadForm;
    }
    if (const Unread why = WhyValueUnread(clause.expr)) return why;
  }
  return std::nullopt;
}

auto DemandedBody::WhyAssignmentUnread(hir::ExprId expr) -> Unread {
  const auto* assign =
      std::get_if<hir::AssignExpr>(&process_->HirExprs().Get(expr).data);
  if (assign == nullptr || assign->compound.has_value() ||
      JoinsWhatCannotBeAsked(*process_, assign->lhs)) {
    return WaitsOnEveryInput::kHoldsAnUnreadForm;
  }
  if (!std::holds_alternative<hir::ImmediateEffect>(assign->timing)) {
    return WaitsOnEveryInput::kAssignsLater;
  }
  if (const Unread why = reads_.WhyUnread(assign->lhs)) return why;
  return WhyValueUnread(assign->rhs);
}

auto DemandedBody::WhyUnread(hir::StmtId stmt) -> Unread {
  const auto unless_absent =
      [&](const std::optional<hir::StmtId>& child) -> Unread {
    return child.has_value() ? WhyUnread(*child) : std::nullopt;
  };
  const auto loops = [] -> Unread { return WaitsOnEveryInput::kLoops; };
  const auto unread_form = [] -> Unread {
    return WaitsOnEveryInput::kHoldsAnUnreadForm;
  };
  const auto does_more = [] -> Unread {
    return WaitsOnEveryInput::kMayDoMoreThanAssign;
  };
  return std::visit(
      Overloaded{
          [](const hir::EmptyStmt&) -> Unread { return std::nullopt; },
          [&](const hir::VarDeclStmt& s) -> Unread {
            const hir::ProceduralVarDecl& declared =
                process_->HirBody().code.procedural_vars.Get(s.var);
            if (declared.lifetime_extended) {
              return WaitsOnEveryInput::kHoldsAnUnreadForm;
            }
            return declared.init.has_value() ? WhyValueUnread(*declared.init)
                                             : std::nullopt;
          },
          [&](const hir::ExprStmt& s) -> Unread {
            if (const Unread why = WhyAssignmentUnread(s.expr)) return why;
            const auto& assign = std::get<hir::AssignExpr>(
                process_->HirExprs().Get(s.expr).data);
            if (VariableWrittenBy(*process_, assign.lhs).has_value()) {
              sets_a_variable_.insert(stmt);
            }
            return std::nullopt;
          },
          [&](const hir::BlockStmt& s) -> Unread {
            bool sets = false;
            for (const hir::StmtId child : s.statements) {
              if (const Unread why = WhyUnread(child)) return why;
              sets = sets || sets_a_variable_.contains(child);
            }
            if (sets) sets_a_variable_.insert(stmt);
            return std::nullopt;
          },
          [&](const hir::IfStmt& s) -> Unread {
            if (s.check.has_value()) {
              return WaitsOnEveryInput::kMayDoMoreThanAssign;
            }
            if (const Unread why = WhyConditionsUnread(s.conditions)) {
              return why;
            }
            if (const Unread why = WhyUnread(s.then_stmt)) return why;
            if (const Unread why = unless_absent(s.else_stmt)) return why;
            if (sets_a_variable_.contains(s.then_stmt) ||
                (s.else_stmt.has_value() &&
                 sets_a_variable_.contains(*s.else_stmt))) {
              sets_a_variable_.insert(stmt);
            }
            return std::nullopt;
          },
          [&](const hir::CaseStmt& s) -> Unread {
            leaves_any_out_ = true;
            if (s.check.has_value()) {
              return WaitsOnEveryInput::kMayDoMoreThanAssign;
            }
            if (const Unread why = WhyValueUnread(s.condition)) return why;
            if (const Unread why = unless_absent(s.default_stmt)) return why;
            bool sets = s.default_stmt.has_value() &&
                        sets_a_variable_.contains(*s.default_stmt);
            for (const hir::CaseItem& item : s.items) {
              if (const Unread why = WhyUnread(item.stmt)) return why;
              for (const hir::ExprId label : item.labels) {
                if (const Unread why = reads_.WhyUnread(label)) return why;
              }
              sets = sets || sets_a_variable_.contains(item.stmt);
            }
            if (sets) sets_a_variable_.insert(stmt);
            return std::nullopt;
          },
          // A loop's body is one text run many times, each with values of its
          // own.
          [&](const hir::ForStmt&) { return loops(); },
          [&](const hir::ForeachStmt&) { return loops(); },
          [&](const hir::WhileStmt&) { return loops(); },
          [&](const hir::RepeatStmt&) { return loops(); },
          [&](const hir::DoWhileStmt&) { return loops(); },
          [&](const hir::ForeverStmt&) { return loops(); },
          [&](const hir::BreakStmt&) { return loops(); },
          [&](const hir::ContinueStmt&) { return loops(); },
          [&](const hir::ReturnStmt&) { return unread_form(); },
          [&](const hir::PatternCaseStmt&) { return unread_form(); },
          [&](const hir::RandCaseStmt&) { return does_more(); },
          [&](const hir::ForkStmt&) { return does_more(); },
          [&](const hir::AssertStmt&) { return does_more(); },
          [&](const hir::CoverStmt&) { return does_more(); },
          [&](const hir::ConcurrentAssertStmt&) { return does_more(); },
          [&](const hir::ConcurrentCoverStmt&) { return does_more(); },
          [&](const hir::ExpectStmt&) { return does_more(); },
          [&](const hir::TimedStmt&) { return does_more(); },
          [&](const hir::DelayedAssignStmt&) { return does_more(); },
          [&](const hir::EventTriggerStmt&) { return does_more(); },
          [&](const hir::WaitStmt&) { return does_more(); },
          [&](const hir::WaitOrderStmt&) { return does_more(); },
          [&](const hir::WaitForkStmt&) { return does_more(); },
          [&](const hir::DisableForkStmt&) { return does_more(); },
          [&](const hir::DisableStmt&) { return does_more(); },
          [&](const hir::ProceduralContinuousAssignStmt&) {
            return does_more();
          },
          [&](const hir::ProceduralContinuousEndStmt&) { return does_more(); },
          [&](const hir::ConstraintStmt&) { return does_more(); }},
      process_->HirBody().stmts.Get(stmt).data);
}

auto DemandedBody::LowerStmt(const hir::Stmt& stmt, const WalkFrame& frame)
    -> diag::Result<mir::Stmt> {
  const auto unread = [] -> diag::Result<mir::Stmt> {
    throw InternalError(
        "DemandedBody::LowerStmt: a statement with no reading here was found "
        "to have one -- please report this as a bug");
  };
  return std::visit(
      Overloaded{
          [](const hir::EmptyStmt&) { return LowerEmptyStmt(); },
          [&](const hir::VarDeclStmt& s) { return LowerDeclaration(s, frame); },
          [&](const hir::ExprStmt& s) { return LowerAssignment(s, frame); },
          [&](const hir::BlockStmt& s) {
            return LowerBlockStmt(*process_, frame, s);
          },
          [&](const hir::IfStmt& s) { return LowerIf(s, frame); },
          [&](const hir::CaseStmt& s) { return LowerCase(s, frame); },
          [&](const hir::ForStmt&) { return unread(); },
          [&](const hir::ForeachStmt&) { return unread(); },
          [&](const hir::WhileStmt&) { return unread(); },
          [&](const hir::RepeatStmt&) { return unread(); },
          [&](const hir::DoWhileStmt&) { return unread(); },
          [&](const hir::ForeverStmt&) { return unread(); },
          [&](const hir::BreakStmt&) { return unread(); },
          [&](const hir::ContinueStmt&) { return unread(); },
          [&](const hir::ReturnStmt&) { return unread(); },
          [&](const hir::PatternCaseStmt&) { return unread(); },
          [&](const hir::RandCaseStmt&) { return unread(); },
          [&](const hir::ForkStmt&) { return unread(); },
          [&](const hir::AssertStmt&) { return unread(); },
          [&](const hir::CoverStmt&) { return unread(); },
          [&](const hir::ConcurrentAssertStmt&) { return unread(); },
          [&](const hir::ConcurrentCoverStmt&) { return unread(); },
          [&](const hir::ExpectStmt&) { return unread(); },
          [&](const hir::TimedStmt&) { return unread(); },
          [&](const hir::DelayedAssignStmt&) { return unread(); },
          [&](const hir::EventTriggerStmt&) { return unread(); },
          [&](const hir::WaitStmt&) { return unread(); },
          [&](const hir::WaitOrderStmt&) { return unread(); },
          [&](const hir::WaitForkStmt&) { return unread(); },
          [&](const hir::DisableForkStmt&) { return unread(); },
          [&](const hir::DisableStmt&) { return unread(); },
          [&](const hir::ProceduralContinuousAssignStmt&) { return unread(); },
          [&](const hir::ProceduralContinuousEndStmt&) { return unread(); },
          [&](const hir::ConstraintStmt&) { return unread(); }},
      stmt.data);
}

auto DemandedBody::LowerDeclaration(
    const hir::VarDeclStmt& stmt, const WalkFrame& frame)
    -> diag::Result<mir::Stmt> {
  const mir::LocalId rests_on = reads_.DeclareVariable(frame, stmt.var);
  const hir::ProceduralVarDecl& declared =
      process_->HirBody().code.procedural_vars.Get(stmt.var);
  if (declared.init.has_value()) {
    auto added = reads_.AddDemandedBy(frame, *declared.init, rests_on);
    if (!added) return std::unexpected(std::move(added.error()));
  }
  return LowerVarDeclStmt(*process_, frame, stmt);
}

auto DemandedBody::LowerAssignment(
    const hir::ExprStmt& stmt, const WalkFrame& frame)
    -> diag::Result<mir::Stmt> {
  const mir::CompilationUnit& unit = process_->Owner().Unit();
  const auto& assign =
      std::get<hir::AssignExpr>(process_->HirExprs().Get(stmt.expr).data);
  mir::Builder block = frame.Builder();
  if (const std::optional<VariableWritten> variable =
          VariableWrittenBy(*process_, assign.lhs)) {
    // What the variable held may be part of the value, so its own set is
    // replaced only once the value's is made.
    const mir::LocalId rests_on = reads_.DeclareSet(frame);
    if (auto added = reads_.AddDemandedBy(frame, assign.rhs, rests_on);
        !added) {
      return std::unexpected(std::move(added.error()));
    }
    if (!variable->whole) {
      if (auto added = reads_.AddReadBy(frame, assign.lhs, rests_on); !added) {
        return std::unexpected(std::move(added.error()));
      }
    }
    AssignLocal(
        unit, block, reads_.SetOf(variable->var),
        block.ReadLocal(rests_on, unit.builtins.machine_int64));
    return LowerExprStmt(*process_, frame, stmt);
  }
  auto value = process_->LowerExpr(process_->HirExprs().Get(assign.rhs), frame);
  if (!value) return std::unexpected(std::move(value.error()));
  auto target =
      LowerLvalue(*process_, process_->HirExprs().Get(assign.lhs), frame);
  if (!target) return std::unexpected(std::move(target.error()));
  if (auto asked = ReturnUnlessHeld(
          *process_, frame, *target,
          block.AsValue(unit.types, block.Add(*std::move(value))));
      !asked) {
    return std::unexpected(std::move(asked.error()));
  }
  if (auto added = reads_.AddReadBy(frame, assign.lhs, *answer_); !added) {
    return std::unexpected(std::move(added.error()));
  }
  if (auto added = reads_.AddDemandedBy(frame, assign.rhs, *answer_); !added) {
    return std::unexpected(std::move(added.error()));
  }
  return LowerEmptyStmt();
}

// The first clause is always evaluated, and each after it only where the ones
// before it hold (LRM 12.6.2).
auto DemandedBody::AddConditions(
    const std::vector<hir::ConditionClause>& conditions, const WalkFrame& frame)
    -> diag::Result<void> {
  bool first = true;
  for (const hir::ConditionClause& clause : conditions) {
    auto added = first ? reads_.AddDemandedBy(frame, clause.expr, *answer_)
                       : reads_.AddReadBy(frame, clause.expr, *answer_);
    if (!added) return added;
    first = false;
  }
  return {};
}

// Where the condition holds and there is no `else`, the branch alone says what
// is left behind: were the condition to stop holding, nothing would be stored,
// and what the branch would have stored is there already. A variable the body
// declares is not left behind, so a branch writing one rests on its condition
// however that comes out.
auto DemandedBody::LowerIf(const hir::IfStmt& stmt, const WalkFrame& frame)
    -> diag::Result<mir::Stmt> {
  const bool rests_on_branch_alone =
      !stmt.else_stmt.has_value() && !sets_a_variable_.contains(stmt.then_stmt);
  if (!rests_on_branch_alone) {
    if (auto added = AddConditions(stmt.conditions, frame); !added) {
      return std::unexpected(std::move(added.error()));
    }
  }
  mir::Builder block = frame.Builder();
  auto test =
      ClauseSeriesPredicate(*process_, frame, stmt.conditions).evaluate(frame);
  if (!test) return std::unexpected(std::move(test.error()));
  auto then_branch = LowerStmtIntoChildScope(*process_, frame, stmt.then_stmt);
  if (!then_branch) return std::unexpected(std::move(then_branch.error()));
  std::optional<mir::BlockId> else_branch;
  if (stmt.else_stmt.has_value()) {
    auto lowered = LowerStmtIntoChildScope(*process_, frame, *stmt.else_stmt);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    else_branch = block.AddScope(*std::move(lowered));
  } else if (rests_on_branch_alone) {
    mir::Block not_taken;
    if (auto added =
            AddConditions(stmt.conditions, frame.WithBlock(&not_taken));
        !added) {
      return std::unexpected(std::move(added.error()));
    }
    else_branch = block.AddScope(std::move(not_taken));
  }
  return mir::Stmt{
      .data = mir::IfStmt{
          .condition =
              mir::ReduceToCondition(process_->Owner().Unit(), block, *test),
          .then_scope = block.AddScope(*std::move(then_branch)),
          .else_scope = else_branch}};
}

auto DemandedBody::LowerCase(const hir::CaseStmt& stmt, const WalkFrame& frame)
    -> diag::Result<mir::Stmt> {
  if (auto added = reads_.AddDemandedBy(frame, stmt.condition, *answer_);
      !added) {
    return std::unexpected(std::move(added.error()));
  }
  for (const hir::CaseItem& item : stmt.items) {
    for (const hir::ExprId label : item.labels) {
      if (auto added = reads_.AddReadBy(frame, label, *answer_); !added) {
        return std::unexpected(std::move(added.error()));
      }
    }
  }
  return LowerCaseStmt(*process_, frame, stmt);
}

}  // namespace lyra::lowering::hir_to_mir

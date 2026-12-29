#include "lyra/lowering/ast_to_hir/statement/branches.hpp"

#include <expected>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/Statement.h>
#include <slang/ast/statements/ConditionalStatements.h>
#include <slang/ast/statements/MiscStatements.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/case_keyword.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/expression/operators.hpp"
#include "lyra/lowering/ast_to_hir/pattern.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/statement/assertions.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/support/assertion_control.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// The check of `statement`, a qualified statement written at `span`, which the
// assertion control tasks select its violation reports by (LRM 12.4.2, 20.11).
auto LowerUniquePriorityCheck(
    const WalkFrame& frame, const slang::ast::Statement& statement,
    slang::ast::UniquePriorityCheck check, source::Span span)
    -> std::optional<hir::QualifiedCheck> {
  const auto checked = [&](hir::UniquePriorityCheck keyword,
                           support::AssertionType type) {
    return hir::QualifiedCheck{
        .keyword = keyword,
        .control = DeclareControlledAssertion(
            frame, statement, type, std::nullopt, span)};
  };
  switch (check) {
    case slang::ast::UniquePriorityCheck::None:
      return std::nullopt;
    case slang::ast::UniquePriorityCheck::Unique:
      return checked(
          hir::UniquePriorityCheck::kUnique, support::AssertionType::kUnique);
    case slang::ast::UniquePriorityCheck::Unique0:
      return checked(
          hir::UniquePriorityCheck::kUnique0, support::AssertionType::kUnique0);
    case slang::ast::UniquePriorityCheck::Priority:
      return checked(
          hir::UniquePriorityCheck::kPriority,
          support::AssertionType::kPriority);
  }
  throw InternalError(
      "LowerUniquePriorityCheck: unknown slang UniquePriorityCheck value");
}

auto LowerLabelTest(slang::ast::CaseStatementCondition condition)
    -> hir::CaseLabelTest {
  switch (condition) {
    case slang::ast::CaseStatementCondition::Normal:
      return hir::CaseKeyword::kCase;
    case slang::ast::CaseStatementCondition::WildcardJustZ:
      return hir::CaseKeyword::kCasez;
    case slang::ast::CaseStatementCondition::WildcardXOrZ:
      return hir::CaseKeyword::kCasex;
    case slang::ast::CaseStatementCondition::Inside:
      return hir::CaseInside{};
  }
  throw InternalError("LowerLabelTest: unknown slang CaseStatementCondition");
}

// A pattern-matching case statement is written with a case keyword: the
// grammar writes `inside` only after a plain `case`, never with `matches`
// (LRM A.6.7).
auto LowerPatternCaseKeyword(slang::ast::CaseStatementCondition condition)
    -> hir::CaseKeyword {
  return std::visit(
      Overloaded{
          [](hir::CaseKeyword keyword) { return keyword; },
          [](hir::CaseInside) -> hir::CaseKeyword {
            throw InternalError(
                "LowerPatternCaseKeyword: a pattern-matching case statement "
                "has no inside form");
          }},
      LowerLabelTest(condition));
}

}  // namespace

auto LowerCaseStmt(
    ProcessLowerer& proc, WalkFrame frame, const slang::ast::CaseStatement& cs,
    source::Span span) -> diag::Result<hir::Stmt> {
  const auto label_test = LowerLabelTest(cs.condition);
  const auto case_check = LowerUniquePriorityCheck(frame, cs, cs.check, span);
  auto cond_expr = LowerCaseOperand(proc, frame, cs.expr, cs.expr);
  if (!cond_expr) return std::unexpected(std::move(cond_expr.error()));
  const hir::ExprId cond_id = frame.Exprs().Add(*std::move(cond_expr));
  const hir::TypePool& types = proc.Owner().Unit().types;
  const hir::TypeId cond_type = frame.Exprs().Get(cond_id).type;
  std::vector<hir::CaseItem> items;
  items.reserve(cs.items.size());
  for (const auto& item : cs.items) {
    std::vector<hir::ExprId> label_ids;
    label_ids.reserve(item.expressions.size());
    for (const auto* label_expr : item.expressions) {
      auto label_or = LowerCaseOperand(proc, frame, cs.expr, *label_expr);
      if (!label_or) return std::unexpected(std::move(label_or.error()));
      label_ids.push_back(NullAsTypeOf(
          types, frame, frame.Exprs().Add(*std::move(label_or)), cond_type));
    }
    auto item_stmt = proc.LowerStmt(*item.stmt, frame);
    if (!item_stmt) return std::unexpected(std::move(item_stmt.error()));
    const hir::StmtId item_id =
        frame.current_procedural_body->stmts.Add(*std::move(item_stmt));
    items.push_back(
        hir::CaseItem{.labels = std::move(label_ids), .stmt = item_id});
  }
  std::optional<hir::StmtId> default_id;
  if (cs.defaultCase != nullptr) {
    auto default_stmt = proc.LowerStmt(*cs.defaultCase, frame);
    if (!default_stmt) return std::unexpected(std::move(default_stmt.error()));
    default_id =
        frame.current_procedural_body->stmts.Add(*std::move(default_stmt));
  }
  return hir::Stmt{
      .data =
          hir::CaseStmt{
              .label_test = label_test,
              .condition = cond_id,
              .items = std::move(items),
              .default_stmt = default_id,
              .check = case_check},
      .span = frame.InternSpan(span)};
}

auto LowerConditionalStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ConditionalStatement& cs, source::Span span)
    -> diag::Result<hir::Stmt> {
  const auto if_check = LowerUniquePriorityCheck(frame, cs, cs.check, span);
  auto clauses_or = LowerConditionClauses(proc, frame, cs.conditions);
  if (!clauses_or) return std::unexpected(std::move(clauses_or.error()));
  auto then_stmt = proc.LowerStmt(cs.ifTrue, frame);
  if (!then_stmt) return std::unexpected(std::move(then_stmt.error()));
  const hir::StmtId then_id =
      frame.current_procedural_body->stmts.Add(*std::move(then_stmt));
  std::optional<hir::StmtId> else_id;
  if (cs.ifFalse != nullptr) {
    auto else_stmt = proc.LowerStmt(*cs.ifFalse, frame);
    if (!else_stmt) return std::unexpected(std::move(else_stmt.error()));
    else_id = frame.current_procedural_body->stmts.Add(*std::move(else_stmt));
  }
  return hir::Stmt{
      .data =
          hir::IfStmt{
              .conditions = *std::move(clauses_or),
              .then_stmt = then_id,
              .else_stmt = else_id,
              .check = if_check},
      .span = frame.InternSpan(span)};
}

auto LowerPatternCaseStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::PatternCaseStatement& cs, source::Span span)
    -> diag::Result<hir::Stmt> {
  const auto case_check = LowerUniquePriorityCheck(frame, cs, cs.check, span);
  const hir::CaseKeyword keyword = LowerPatternCaseKeyword(cs.condition);
  auto cond_expr = proc.LowerExpr(cs.expr, frame);
  if (!cond_expr) return std::unexpected(std::move(cond_expr.error()));
  const hir::ExprId cond_id = frame.Exprs().Add(*std::move(cond_expr));
  std::vector<hir::PatternCaseItem> items;
  items.reserve(cs.items.size());
  for (const auto& item : cs.items) {
    auto pat_or =
        AddPattern(proc, frame, *item.pattern, frame.Exprs().Get(cond_id).type);
    if (!pat_or) return std::unexpected(std::move(pat_or.error()));
    std::optional<hir::ExprId> filter_id;
    if (item.filter != nullptr) {
      auto filter_or = proc.LowerExpr(*item.filter, frame);
      if (!filter_or) return std::unexpected(std::move(filter_or.error()));
      filter_id = frame.Exprs().Add(*std::move(filter_or));
    }
    auto stmt_or = proc.LowerStmt(*item.stmt, frame);
    if (!stmt_or) return std::unexpected(std::move(stmt_or.error()));
    const hir::StmtId stmt_id =
        frame.current_procedural_body->stmts.Add(*std::move(stmt_or));
    items.push_back(
        hir::PatternCaseItem{
            .pattern = *pat_or, .filter = filter_id, .stmt = stmt_id});
  }
  std::optional<hir::StmtId> default_id;
  if (cs.defaultCase != nullptr) {
    auto default_stmt = proc.LowerStmt(*cs.defaultCase, frame);
    if (!default_stmt) return std::unexpected(std::move(default_stmt.error()));
    default_id =
        frame.current_procedural_body->stmts.Add(*std::move(default_stmt));
  }
  return hir::Stmt{
      .data =
          hir::PatternCaseStmt{
              .keyword = keyword,
              .condition = cond_id,
              .items = std::move(items),
              .default_stmt = default_id,
              .check = case_check},
      .span = frame.InternSpan(span)};
}

auto LowerRandCaseStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::RandCaseStatement& rs, source::Span span)
    -> diag::Result<hir::Stmt> {
  std::vector<hir::RandCaseItem> items;
  items.reserve(rs.items.size());
  for (const auto& item : rs.items) {
    auto weight_or = proc.LowerExpr(*item.expr, frame);
    if (!weight_or) return std::unexpected(std::move(weight_or.error()));
    const hir::ExprId weight_id = frame.Exprs().Add(*std::move(weight_or));
    auto stmt_or = proc.LowerStmt(*item.stmt, frame);
    if (!stmt_or) return std::unexpected(std::move(stmt_or.error()));
    const hir::StmtId stmt_id =
        frame.current_procedural_body->stmts.Add(*std::move(stmt_or));
    items.push_back(hir::RandCaseItem{.weight = weight_id, .stmt = stmt_id});
  }
  return hir::Stmt{
      .data = hir::RandCaseStmt{.items = std::move(items)},
      .span = frame.InternSpan(span)};
}

}  // namespace lyra::lowering::ast_to_hir

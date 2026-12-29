#include "lyra/lowering/ast_to_hir/statement/loops.hpp"

#include <expected>
#include <optional>
#include <utility>
#include <vector>

#include <slang/ast/Statement.h>
#include <slang/ast/statements/LoopStatements.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace lyra::lowering::ast_to_hir {

auto LowerForLoopStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ForLoopStatement& fs, source::Span span)
    -> diag::Result<hir::Stmt> {
  // slang elaborates `for (int i = 0; ...)` as an independent preceding
  // VariableDeclStatement plus a ForLoopStatement whose `initializers` is
  // empty and `loopVars` only points at the already-declared symbol. The
  // preceding VarDeclStatement carries the initializer, so loopVars is
  // informational only and is ignored here.
  std::vector<hir::ExprId> hir_init;
  hir_init.reserve(fs.initializers.size());
  for (const auto* init_expr : fs.initializers) {
    auto init_or = proc.LowerExpr(*init_expr, frame);
    if (!init_or) return std::unexpected(std::move(init_or.error()));
    hir_init.push_back(frame.Exprs().Add(*std::move(init_or)));
  }
  std::optional<hir::ExprId> cond_id;
  if (fs.stopExpr != nullptr) {
    auto cond_or = proc.LowerExpr(*fs.stopExpr, frame);
    if (!cond_or) return std::unexpected(std::move(cond_or.error()));
    cond_id = frame.Exprs().Add(*std::move(cond_or));
  }
  std::vector<hir::ExprId> step_ids;
  step_ids.reserve(fs.steps.size());
  for (const auto* step_expr : fs.steps) {
    auto step_or = proc.LowerExpr(*step_expr, frame);
    if (!step_or) return std::unexpected(std::move(step_or.error()));
    step_ids.push_back(frame.Exprs().Add(*std::move(step_or)));
  }
  auto body_stmt = proc.LowerStmt(fs.body, frame);
  if (!body_stmt) return std::unexpected(std::move(body_stmt.error()));
  const hir::StmtId body_id =
      frame.current_procedural_body->stmts.Add(*std::move(body_stmt));
  return hir::Stmt{
      .data =
          hir::ForStmt{
              .init = std::move(hir_init),
              .condition = cond_id,
              .step = std::move(step_ids),
              .body = body_id},
      .span = frame.InternSpan(span)};
}

auto LowerWhileLoopStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::WhileLoopStatement& ws, source::Span span)
    -> diag::Result<hir::Stmt> {
  auto cond_or = proc.LowerExpr(ws.cond, frame);
  if (!cond_or) return std::unexpected(std::move(cond_or.error()));
  const hir::ExprId cond_id = frame.Exprs().Add(*std::move(cond_or));
  auto body_or = proc.LowerStmt(ws.body, frame);
  if (!body_or) return std::unexpected(std::move(body_or.error()));
  const hir::StmtId body_id =
      frame.current_procedural_body->stmts.Add(*std::move(body_or));
  return hir::Stmt{
      .data = hir::WhileStmt{.condition = cond_id, .body = body_id},
      .span = frame.InternSpan(span)};
}

auto LowerRepeatLoopStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::RepeatLoopStatement& rs, source::Span span)
    -> diag::Result<hir::Stmt> {
  auto count_or = proc.LowerExpr(rs.count, frame);
  if (!count_or) return std::unexpected(std::move(count_or.error()));
  const hir::ExprId count_id = frame.Exprs().Add(*std::move(count_or));
  auto body_or = proc.LowerStmt(rs.body, frame);
  if (!body_or) return std::unexpected(std::move(body_or.error()));
  const hir::StmtId body_id =
      frame.current_procedural_body->stmts.Add(*std::move(body_or));
  return hir::Stmt{
      .data = hir::RepeatStmt{.count = count_id, .body = body_id},
      .span = frame.InternSpan(span)};
}

auto LowerDoWhileLoopStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::DoWhileLoopStatement& ds, source::Span span)
    -> diag::Result<hir::Stmt> {
  auto body_or = proc.LowerStmt(ds.body, frame);
  if (!body_or) return std::unexpected(std::move(body_or.error()));
  const hir::StmtId body_id =
      frame.current_procedural_body->stmts.Add(*std::move(body_or));
  auto cond_or = proc.LowerExpr(ds.cond, frame);
  if (!cond_or) return std::unexpected(std::move(cond_or.error()));
  const hir::ExprId cond_id = frame.Exprs().Add(*std::move(cond_or));
  return hir::Stmt{
      .data = hir::DoWhileStmt{.condition = cond_id, .body = body_id},
      .span = frame.InternSpan(span)};
}

auto LowerForeverLoopStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ForeverLoopStatement& fs, source::Span span)
    -> diag::Result<hir::Stmt> {
  auto body_or = proc.LowerStmt(fs.body, frame);
  if (!body_or) return std::unexpected(std::move(body_or.error()));
  const hir::StmtId body_id =
      frame.current_procedural_body->stmts.Add(*std::move(body_or));
  return hir::Stmt{
      .data = hir::ForeverStmt{.body = body_id},
      .span = frame.InternSpan(span)};
}

}  // namespace lyra::lowering::ast_to_hir

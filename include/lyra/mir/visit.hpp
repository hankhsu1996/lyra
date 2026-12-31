#pragma once

#include <algorithm>

#include "lyra/diag/failure_context.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::mir {

// Calls `visit` with the id of each statement `block` runs and the statement,
// in the order they run, a failure meanwhile standing at that statement. What
// `visit` looks up may be broken, and the lookup that fails knows neither the
// statement nor where it was written, so it is the walk that says so. A block
// nested in this one is the caller's to visit.
void VisitStmts(const Block& block, const auto& visit) {
  for (const StmtId id : block.root_stmts) {
    const Stmt& stmt = block.stmts.Get(id);
    const diag::FailureContext at(stmt.span);
    visit(id, stmt);
  }
}

// The same for each expression of `block`, an operand before what takes it.
void VisitExprs(const Block& block, const auto& visit) {
  diag::FailureContext at(source::SpanId{});
  for (const ExprId id : block.exprs.Ids()) {
    const Expr& expr = block.exprs.Get(id);
    at.MoveTo(expr.span);
    visit(id, expr);
  }
}

// Calls `visit` with `block` and then each block nested in it at any depth.
void ForEachBlock(const Block& block, const auto& visit) {
  visit(block);
  for (const Block& nested : block.child_scopes) {
    ForEachBlock(nested, visit);
  }
}

// Whether `holds` of any expression of `block`, or of a block nested in it at
// any depth, asked with the block holding the expression, its id there and the
// expression, a failure meanwhile standing at that expression. Nothing is
// asked past the first it holds of.
auto AnyExpr(const Block& block, const auto& holds) -> bool {
  bool found = false;
  VisitExprs(block, [&](ExprId id, const Expr& expr) {
    found = found || holds(block, id, expr);
  });
  return found ||
         std::ranges::any_of(block.child_scopes, [&](const Block& nested) {
           return AnyExpr(nested, holds);
         });
}

}  // namespace lyra::mir

#include "lyra/lowering/hir_to_mir/operand_walk.hpp"

#include <optional>
#include <variant>

#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

void WalkStmt(const OperandWalk& walk, hir::StmtId id) {
  const hir::Stmt& stmt = walk.body->stmts.Get(id);
  if (const auto* declared = std::get_if<hir::VarDeclStmt>(&stmt.data)) {
    const std::optional<hir::ExprId> init =
        walk.body->code.procedural_vars.Get(declared->var).init;
    if (init.has_value()) walk(*init);
  }
  hir::ForEachExpr(stmt.data, walk.Evaluated());
  hir::ForEachChildStmt(
      stmt.data, [&](hir::StmtId child) { WalkStmt(walk, child); });
}

}  // namespace lyra::lowering::hir_to_mir

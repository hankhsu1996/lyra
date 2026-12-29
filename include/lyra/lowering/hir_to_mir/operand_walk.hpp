#pragma once

#include <functional>

#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

// Visits every expression one evaluated from `expr` is made of, `expr` among
// them, as long as `visit` answers that it goes on below the one it was handed.
// Only what is evaluated where it stands is followed.
struct OperandWalk {
  const hir::ProceduralBody* body;
  const std::function<bool(hir::ExprId)>* visit;

  void operator()(hir::ExprId id) const {
    if (!(*visit)(id)) return;
    hir::ForEachOperand(body->code.exprs.Get(id).data, Evaluated());
  }
  // The reach handing this walk what the holder it is given evaluates.
  [[nodiscard]] auto Evaluated() const -> hir::EvaluatedOperands<OperandWalk> {
    return {.trees = body->Trees(), .visit = this};
  }
};

// Visits every expression the statement `id` evaluates, its own and its
// children's, a variable's declaration assignment included.
void WalkStmt(const OperandWalk& walk, hir::StmtId id);

}  // namespace lyra::lowering::hir_to_mir

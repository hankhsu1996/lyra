#pragma once

#include <functional>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr_id.hpp"

namespace lyra::lowering::hir_to_mir {

class ExprLowerer;

// Evaluates a select a path element was written with, in the block a walk
// along the path is writing, as the machine integer a set of objects is asked
// by. The expression belongs to whoever holds the path, so that is who lowers
// it.
using SelectEvaluator = std::function<diag::Result<mir::ExprId>(hir::ExprId)>;

// The selects of a path `lowerer` holds, evaluated where `frame` writes.
auto EvaluateSelectsIn(ExprLowerer& lowerer, const WalkFrame& frame)
    -> SelectEvaluator;

}  // namespace lyra::lowering::hir_to_mir

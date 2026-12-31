#pragma once

#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::mir {

// Whether `a` and `b`, two expressions of `block`, are the same operation, at
// the same type, of operands of which the same holds, as clang's `hasSameExpr`
// asks of two of its own. Two that only read then give one value where nothing
// they read is written between them; one that draws a random number, say, gives
// another each time it is evaluated. Expressions this cannot tell of are
// answered as different.
[[nodiscard]] auto IsSameExpression(const Block& block, ExprId a, ExprId b)
    -> bool;

}  // namespace lyra::mir

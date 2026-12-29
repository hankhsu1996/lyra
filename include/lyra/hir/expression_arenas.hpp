#pragma once

#include <optional>

#include "lyra/base/arena.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/hir/constraint.hpp"
#include "lyra/hir/constraint_id.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/pattern_id.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/procedural_var_id.hpp"

namespace lyra::hir {

// The expressions one piece of code is written with, and what an expression
// can name beside another expression: a pattern (LRM 12.6), the constraints of
// a call of `randomize()` (LRM 18.7), and a variable, which a constraint's
// `foreach` declares even where no block does (LRM 18.5.7). The ids of each
// index the arenas of the code that holds them, whether that code is a body's
// or a scope's own, since an expression means the same in either.
struct ExpressionArenas {
  base::Arena<Expr, ExprId> exprs;
  base::Arena<Pattern, PatternId> patterns;
  base::Arena<Constraint, ConstraintId> constraints;
  base::Registry<ProceduralVarDecl, ProceduralVarId> procedural_vars;

  // The arenas holding every tree these expressions name, a property and a
  // sequence being ones only an assertion names.
  [[nodiscard]] auto Trees() const -> TreeArenas {
    return TreeArenas{
        .patterns = &patterns,
        .properties = std::nullopt,
        .constraints = &constraints};
  }

  auto operator==(const ExpressionArenas&) const -> bool = default;
};

}  // namespace lyra::hir

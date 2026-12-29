#pragma once

#include "lyra/base/arena.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/constraint.hpp"
#include "lyra/hir/constraint_id.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/pattern_id.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"

namespace lyra::hir {

// What procedural code is made of: the statements, expressions, patterns and
// local variables of one body, in the arenas its ids index into. A process, a
// subroutine, and the action of a concurrent assertion are all this.
//
// `root_scope` is the body's declaration-semantics entry -- the implicit root
// scope owning top-level locals and any directly-nested begin/end child scopes
// -- and belongs to the body because declarations do. Where execution *enters*
// does not: a procedure enters at one statement, and an assertion's action at
// whichever arm an outcome selects, so each owner states its own entries and
// none of them is a property of the body.
struct ProceduralBody {
  ProceduralScopeId root_scope{};
  base::Arena<Expr, ExprId> exprs;
  base::Arena<Stmt, StmtId> stmts;
  base::Arena<Pattern, PatternId> patterns;
  // The sequence and property trees of the concurrent assertions written in
  // this body. They sit beside the expressions rather than in the scope's
  // arenas because that is where the expressions they read are.
  base::Arena<SequenceExpr, SequenceExprId> sequence_exprs;
  base::Arena<PropertyExpr, PropertyExprId> property_exprs;
  // What the instances in those trees enter. A property's is named before its
  // body is lowered, since a recursive instance in the body names it (LRM
  // 16.12.17).
  base::Arena<SequenceInstantiation, SequenceInstantiationId>
      sequence_instantiations;
  base::Registry<PropertyInstantiation, PropertyInstantiationId>
      property_instantiations;
  // The constraints written in this body (LRM 18.5, 18.7), beside the
  // expressions they read for the same reason.
  base::Arena<Constraint, ConstraintId> constraints;
  base::Registry<ProceduralVarDecl, ProceduralVarId> procedural_vars;
  // The statements of this body the assertion control tasks select, each
  // declared by the scope it stands in.
  base::Arena<ControlledAssertionDecl, ControlledAssertionId>
      controlled_assertions;

  // The arenas holding every tree this body's expressions name.
  [[nodiscard]] auto Trees() const -> TreeArenas {
    return TreeArenas{
        .patterns = &patterns,
        .properties =
            PropertyTrees{
                .properties = &property_exprs,
                .sequences = &sequence_exprs,
                .sequence_instantiations = &sequence_instantiations,
                .property_instantiations = &property_instantiations},
        .constraints = &constraints};
  }

  auto operator==(const ProceduralBody&) const -> bool = default;
};

}  // namespace lyra::hir

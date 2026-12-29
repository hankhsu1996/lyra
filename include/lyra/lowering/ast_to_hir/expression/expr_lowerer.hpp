#pragma once

#include <optional>
#include <unordered_map>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/constraint.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expression_arenas.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"

namespace slang::ast {
class Constraint;
class Expression;
class Symbol;
class ValueRangeExpression;
class ValueSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

class UnitLowerer;

// Lowers the expressions of one piece of code: a process's, a subroutine's, or
// a scope's own, written outside every body of it. An expression means the same
// in each (LRM 11), so every form has one handler taking this, and what differs
// between them is only what a name written there resolves to: a variable of the
// code itself, which is held here, or a declaration around it. What a body or a
// scope is made of besides its expressions is lowered by what derives from
// this.
class ExprLowerer {
 public:
  // `containing_symbol` is the declaration whose code the expressions are: the
  // process, the subroutine, or the scope itself.
  ExprLowerer(
      UnitLowerer& unit_lowerer, const slang::ast::Symbol& containing_symbol)
      : owner_(&unit_lowerer), containing_symbol_(&containing_symbol) {
  }

  [[nodiscard]] auto Owner() -> UnitLowerer& {
    return *owner_;
  }
  [[nodiscard]] auto Owner() const -> const UnitLowerer& {
    return *owner_;
  }
  [[nodiscard]] auto ContainingSymbol() const -> const slang::ast::Symbol& {
    return *containing_symbol_;
  }

  auto LowerExpr(const slang::ast::Expression& expr, WalkFrame frame)
      -> diag::Result<hir::Expr>;

  // The value range `range` (LRM 11.4.13) with `left` and `right` as its
  // operands: its own, or those it was written with where the front end has
  // cast each to a type the construct holding the range compares it at.
  auto LowerValueRange(
      const slang::ast::ValueRangeExpression& range,
      const slang::ast::Expression& left, const slang::ast::Expression& right,
      WalkFrame frame) -> diag::Result<hir::Expr>;

  // A constraint (LRM 18.5), the constraints nested in it stored beside the
  // expressions they read, where it names them.
  auto LowerConstraint(
      const slang::ast::Constraint& constraint, WalkFrame frame)
      -> diag::Result<hir::Constraint>;

  // The variable of the code that `var` is, or nothing where it is declared
  // elsewhere.
  [[nodiscard]] auto LookupProceduralVar(const slang::ast::ValueSymbol& var)
      const -> std::optional<hir::ProceduralVarId>;

  // The variable `var` is, which a construct written among the expressions
  // declares rather than a block, so no block lists it: a loop variable of a
  // constraint's `foreach` (LRM 18.5.7), or a local variable of a sequence or
  // property instance (LRM 16.10), of which each thread evaluating the
  // instance holds its own copy. A construct lowered again declares the same
  // variables.
  auto EnsureConstructVar(
      hir::ExpressionArenas& code, const slang::ast::ValueSymbol& var,
      hir::TypeId type) -> hir::ProceduralVarId;

 protected:
  // Mints the identity of `var`, a variable of `code`, which each reference to
  // it resolves to from here on.
  auto DeclareVar(
      hir::ExpressionArenas& code, const slang::ast::ValueSymbol& var)
      -> hir::ProceduralVarId;

 private:
  UnitLowerer* owner_;
  const slang::ast::Symbol* containing_symbol_;
  std::unordered_map<const slang::ast::ValueSymbol*, hir::ProceduralVarId>
      procedural_var_bindings_;
};

}  // namespace lyra::lowering::ast_to_hir

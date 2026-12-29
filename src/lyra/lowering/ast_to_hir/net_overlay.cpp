#include "lyra/lowering/ast_to_hir/net_overlay.hpp"

#include <expected>
#include <optional>
#include <utility>
#include <vector>

#include <slang/ast/EvalContext.h>
#include <slang/ast/Expression.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/ValuePath.h>
#include <slang/ast/expressions/OperatorExpressions.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/symbols/VariableSymbols.h>

#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// The net of which `expr`, an operand that is no concatenation, names a part,
// where `expr` is a net or a constant select of one: its whole is its own
// longest static prefix (LRM 11.5.3) and that prefix is rooted at a net.
// Anything else names none.
auto NetOfPart(
    slang::ast::EvalContext& eval_context, const slang::ast::Expression& expr)
    -> const slang::ast::NetSymbol* {
  const slang::ast::ValuePath path(expr, eval_context);
  const slang::ast::ValueSymbol* root = path.rootSymbol();
  if (path.lsp != &expr || path.rootExpr == nullptr || root == nullptr) {
    return nullptr;
  }
  return root->as_if<slang::ast::NetSymbol>();
}

// The operands of `expr` that are no concatenation, in the order written,
// which is most significant first. A concatenation nested in another
// contributes its own operands, so nesting needs nothing of its own.
auto LeafOperands(const slang::ast::Expression& expr)
    -> std::vector<const slang::ast::Expression*> {
  if (expr.kind != slang::ast::ExpressionKind::Concatenation) return {&expr};
  std::vector<const slang::ast::Expression*> leaves;
  for (const slang::ast::Expression* operand :
       expr.as<slang::ast::ConcatenationExpression>().operands()) {
    const std::vector<const slang::ast::Expression*> inner =
        LeafOperands(*operand);
    leaves.insert(leaves.end(), inner.begin(), inner.end());
  }
  return leaves;
}

}  // namespace

auto NetsOfOperands(
    UnitLowerer& unit_lowerer, const slang::ast::Symbol& eval_scope,
    const slang::ast::Expression& expr)
    -> diag::Result<std::vector<std::optional<hir::StructuralNetDecl>>> {
  slang::ast::EvalContext eval_context(
      eval_scope, slang::ast::EvalFlags::SpecparamsAllowed);
  std::vector<std::optional<hir::StructuralNetDecl>> nets;
  for (const slang::ast::Expression* operand : LeafOperands(expr)) {
    const slang::ast::NetSymbol* net = NetOfPart(eval_context, *operand);
    if (net == nullptr) {
      nets.emplace_back();
      continue;
    }
    auto declared = unit_lowerer.NetDeclarationOf(*net);
    if (!declared) return std::unexpected(std::move(declared.error()));
    nets.emplace_back(*std::move(declared));
  }
  return nets;
}

auto NetSideOfLvalue(
    StructuralScopeLowerer& scope, const slang::ast::Symbol& eval_scope,
    const slang::ast::Expression& expr, source::Span span, diag::DiagCode code,
    WalkFrame frame) -> diag::Result<hir::NetSide> {
  slang::ast::EvalContext eval_context(
      eval_scope, slang::ast::EvalFlags::SpecparamsAllowed);
  hir::NetSide parts;
  for (const slang::ast::Expression* operand : LeafOperands(expr)) {
    if (NetOfPart(eval_context, *operand) == nullptr) {
      // LRM 10.11.
      return diag::Fail(
          frame.InternSpan(span), code,
          "an operand that is neither a net nor a constant select of one is "
          "not yet supported where a connection or an alias names some of a "
          "net's bits");
    }
    auto part = scope.LowerExpr(*operand, frame);
    if (!part) return std::unexpected(std::move(part.error()));
    parts.push_back(frame.Exprs().Add(*std::move(part)));
  }
  return parts;
}

}  // namespace lyra::lowering::ast_to_hir

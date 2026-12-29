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
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/symbols/VariableSymbols.h>

#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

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

// Whether `expr` selects part of a name a modport joins several parts under
// (LRM 25.5.4). Which of them it reaches is the index's to say, and an index a
// parameter gives is another in each instance.
auto SelectsFromAJoin(
    slang::ast::EvalContext& eval_context, const slang::ast::Expression& expr)
    -> bool {
  const slang::ast::ValuePath path(expr, eval_context);
  const slang::ast::Symbol* root = path.rootSymbol();
  if (path.rootExpr == &expr || root == nullptr) return false;
  const auto* viewed = root->as_if<slang::ast::ModportPortSymbol>();
  return viewed != nullptr && ViewDefinesTheName(*viewed) &&
         LeafOperands(ViewExpressionOf(*viewed)).size() > 1;
}

// The nets `expr`, an operand that is no concatenation, names a part of, where
// it is a net or a constant select of one: its whole is its own longest static
// prefix (LRM 11.5.3) and that prefix is rooted at a net. Anything else names
// none, and so does a select of several nets joined under a name. A name a
// modport lists is the declaration it was listed for, or what the expression
// written for it names, which may join several nets (LRM 25.5.4).
auto NetsOfPart(
    slang::ast::EvalContext& eval_context, const slang::ast::Expression& expr)
    -> std::vector<const slang::ast::NetSymbol*> {
  const slang::ast::ValuePath path(expr, eval_context);
  const slang::ast::Symbol* root = path.rootSymbol();
  if (path.lsp != &expr || path.rootExpr == nullptr || root == nullptr ||
      SelectsFromAJoin(eval_context, expr)) {
    return {};
  }
  if (const auto* viewed = root->as_if<slang::ast::ModportPortSymbol>()) {
    if (ViewDefinesTheName(*viewed)) {
      if (!ViewNameDesignatesStorage(*viewed)) return {};
      std::vector<const slang::ast::NetSymbol*> joined;
      for (const slang::ast::Expression* operand :
           LeafOperands(ViewExpressionOf(*viewed))) {
        const std::vector<const slang::ast::NetSymbol*> nets =
            NetsOfPart(eval_context, *operand);
        if (nets.empty()) return {};
        joined.insert(joined.end(), nets.begin(), nets.end());
      }
      return joined;
    }
    root = viewed->internalSymbol;
    if (root == nullptr) return {};
  }
  const auto* net = root->as_if<slang::ast::NetSymbol>();
  if (net == nullptr) return {};
  return {net};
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
    const std::vector<const slang::ast::NetSymbol*> named =
        NetsOfPart(eval_context, *operand);
    if (named.empty()) nets.emplace_back();
    for (const slang::ast::NetSymbol* net : named) {
      auto declared = unit_lowerer.NetDeclarationOf(*net);
      if (!declared) return std::unexpected(std::move(declared.error()));
      nets.emplace_back(*std::move(declared));
    }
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
    if (NetsOfPart(eval_context, *operand).empty()) {
      // LRM 10.11 `net_lvalue` holds each operand to a constant select of a net
      // or an assignment pattern, and the front end only warns of an index no
      // element has.
      if (operand->kind ==
          slang::ast::ExpressionKind::SimpleAssignmentPattern) {
        return diag::Fail(
            frame.InternSpan(span), code,
            "an assignment pattern naming nets is not yet supported in an "
            "'inout' connection or an alias");
      }
      if (SelectsFromAJoin(eval_context, *operand)) {
        return diag::Fail(
            frame.InternSpan(span), code,
            "a connection to a select of a name a modport joins several nets "
            "under is not yet supported");
      }
      return diag::Fail(
          frame.InternSpan(span), code,
          "a select of a net at an index that is unknown or out of range is "
          "not yet supported in a connection or an alias");
    }
    auto part = scope.LowerExpr(*operand, frame);
    if (!part) return std::unexpected(std::move(part.error()));
    parts.push_back(frame.Exprs().Add(*std::move(part)));
  }
  return parts;
}

}  // namespace lyra::lowering::ast_to_hir

#include "lyra/lowering/ast_to_hir/net_overlay.hpp"

#include <algorithm>
#include <expected>
#include <iterator>
#include <optional>
#include <utility>
#include <vector>

#include <slang/ast/EvalContext.h>
#include <slang/ast/Expression.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/ValuePath.h>
#include <slang/ast/expressions/AssignmentExpressions.h>
#include <slang/ast/expressions/OperatorExpressions.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/symbols/VariableSymbols.h>

#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"
#include "lyra/lowering/ast_to_hir/port_expression.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// The operands `expr` joins as a net lvalue (LRM 10.11 `net_lvalue`), none of
// them a concatenation or an assignment pattern, in the order written. An
// element of a pattern that is a target is the target written for it, and stays
// the pattern's own element where the two are of different widths, which no
// overlay lays position for position.
auto NetOperands(const slang::ast::Expression& expr)
    -> std::vector<const slang::ast::Expression*> {
  std::vector<const slang::ast::Expression*> operands;
  // A concatenation that makes an unpacked array lists its elements (LRM
  // 10.10), and is a value alone.
  if (const auto* join = expr.as_if<slang::ast::ConcatenationExpression>();
      join != nullptr && join->type->isIntegral()) {
    for (const slang::ast::Expression* operand : join->operands()) {
      std::ranges::copy(NetOperands(*operand), std::back_inserter(operands));
    }
    return operands;
  }
  if (const auto* pattern =
          expr.as_if<slang::ast::SimpleAssignmentPatternExpression>()) {
    for (const slang::ast::Expression* element : pattern->elements()) {
      const slang::ast::Expression* target = ArgLValue(*element);
      const bool as_wide = target != nullptr &&
                           target->type->getBitstreamWidth() ==
                               TypeFillingArg(*element)->getBitstreamWidth();
      std::ranges::copy(
          NetOperands(as_wide ? *target : *element),
          std::back_inserter(operands));
    }
    return operands;
  }
  return {&expr};
}

// The nets `expr`, one of the operands of a net lvalue, names a part of, where
// it is a net or a constant select of one: its whole is its own longest static
// prefix (LRM 11.5.3) and that prefix is rooted at a net. Anything else names
// none. A name a modport lists is the declaration it was listed for, or what
// the expression written for it names, which may join several nets (LRM
// 25.5.4). A select of such a name answers every net joined under it, since
// which of them it reaches is the index's to say, and an index a parameter
// gives is another in each instance.
auto NetsOfPart(
    slang::ast::EvalContext& eval_context, const slang::ast::Expression& expr)
    -> std::vector<const slang::ast::NetSymbol*> {
  const slang::ast::ValuePath path(expr, eval_context);
  const slang::ast::Symbol* root = path.rootSymbol();
  if (path.lsp != &expr || path.rootExpr == nullptr || root == nullptr) {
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
  for (const slang::ast::Expression* operand : NetOperands(expr)) {
    const std::vector<const slang::ast::NetSymbol*> named =
        NetsOfPart(eval_context, *operand);
    std::vector<hir::StructuralNetDecl> declarations;
    declarations.reserve(named.size());
    for (const slang::ast::NetSymbol* net : named) {
      auto declared = unit_lowerer.NetDeclarationOf(*net);
      if (!declared) return std::unexpected(std::move(declared.error()));
      declarations.push_back(*std::move(declared));
    }
    const bool selects =
        slang::ast::ValuePath(*operand, eval_context).rootExpr != operand;
    const bool of_one_type = std::ranges::all_of(
        declarations, [&](const hir::StructuralNetDecl& net) {
          return hir::SameNetType(net, declarations.front());
        });
    if (named.empty() || (selects && !of_one_type)) {
      nets.emplace_back();
    } else {
      std::ranges::move(declarations, std::back_inserter(nets));
    }
  }
  return nets;
}

auto NetSideOfLvalue(
    StructuralScopeLowerer& scope, const slang::ast::Symbol& eval_scope,
    const slang::ast::Expression& expr, source::Span span, WalkFrame frame)
    -> diag::Result<hir::ExprId> {
  slang::ast::EvalContext eval_context(
      eval_scope, slang::ast::EvalFlags::SpecparamsAllowed);
  for (const slang::ast::Expression* operand : NetOperands(expr)) {
    if (!NetsOfPart(eval_context, *operand).empty()) continue;
    if (ArgLValue(*operand) != nullptr) {
      return diag::Fail(
          frame.InternSpan(span), diag::DiagCode::kUnsupportedStructuralMember,
          "an assignment pattern naming a net of another width than the "
          "element it stands for is not yet supported in an 'inout' connection "
          "or an alias");
    }
    // The front end selects each instance's share of what connects to an array
    // of instances (LRM 23.3.3.5).
    if (slang::ast::ValuePath(*operand, eval_context).rootSymbol() == nullptr) {
      return diag::Fail(
          frame.InternSpan(span), diag::DiagCode::kUnsupportedStructuralMember,
          "an assignment pattern shared out over an array of instances is not "
          "yet supported in an 'inout' connection");
    }
    // LRM 10.11 `net_lvalue` holds each operand to a constant select of a net,
    // and the front end only warns of an index no element has.
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedStructuralMember,
        "a select of a net at an index that is unknown or out of range is "
        "not yet supported in a connection or an alias");
  }
  auto side = scope.LowerExpr(expr, frame);
  if (!side) return std::unexpected(std::move(side.error()));
  return frame.Exprs().Add(*std::move(side));
}

}  // namespace lyra::lowering::ast_to_hir

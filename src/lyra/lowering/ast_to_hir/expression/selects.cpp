#include "lyra/lowering/ast_to_hir/expression/selects.hpp"

#include <cstdint>
#include <expected>
#include <utility>

#include <slang/ast/Expression.h>
#include <slang/ast/expressions/SelectExpressions.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/ast/types/Type.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_access.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_decl.hpp"
#include "lyra/lowering/ast_to_hir/expression/drive_target.hpp"
#include "lyra/lowering/ast_to_hir/expression/references.hpp"
#include "lyra/lowering/ast_to_hir/expression/virtual_interface.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"

namespace lyra::lowering::ast_to_hir {

// LRM 7.10.1: `$` in a queue index or slice bound denotes the last element of
// the queue the select is taken from. Which queue that is follows from where
// the `$` stands, so it is stated as a leaf and names none; outside a queue
// select `$` has no value. One standing as a bound of a value range (LRM
// 11.4.13) is no value either and is settled with the range, so it never
// reaches here.
auto LowerUnboundedLiteralProc(
    ProcessLowerer& proc, WalkFrame frame, diag::SourceSpan span)
    -> diag::Result<hir::Expr> {
  if (!frame.within_queue_select) {
    return diag::Fail(
        span, diag::DiagCode::kUnsupportedExpressionForm,
        "'$' is not yet supported except as a queue index, a slice bound, or "
        "a bound of a value range");
  }
  return hir::Expr{
      .type = proc.Owner().Unit().builtins.int_type,
      .data = hir::PrimaryExpr{.data = hir::QueueLastIndex{}},
      .span = span};
}

// The string base realizes as a `getc` query at HIR -> MIR (LRM 6.16.3); the
// queue base ($-index handling) is dynamic-only. slang rejects an element of a
// dynamic type outside procedural code, so those operands never arrive in a
// structural scope -- the guard and the marking of a queue select are uniform
// and the dynamic branches are simply dead there.
template <ExprLowerer Lowerer>
auto LowerElementSelectExpr(
    Lowerer& lowerer, WalkFrame frame,
    const slang::ast::ElementSelectExpression& sel, diag::SourceSpan span)
    -> diag::Result<hir::Expr> {
  const auto& base_canonical = sel.value().type->getCanonicalType();
  if (!base_canonical.isString() && !sel.value().type->isIntegral() &&
      !sel.value().type->isUnpackedArray()) {
    return diag::Fail(
        span, diag::DiagCode::kUnsupportedExpressionForm,
        "an element select of a value that is not integral, a string, or an "
        "unpacked array is not yet supported");
  }
  auto base_or = lowerer.LowerExpr(sel.value(), frame);
  if (!base_or) return std::unexpected(std::move(base_or.error()));
  const hir::ExprId base_id = frame.Exprs().Add(*std::move(base_or));

  const WalkFrame idx_frame =
      sel.value().type->isQueue() ? frame.WithinQueueSelect() : frame;
  auto idx_or = lowerer.LowerExpr(sel.selector(), idx_frame);
  if (!idx_or) return std::unexpected(std::move(idx_or.error()));
  const hir::ExprId idx_id = frame.Exprs().Add(*std::move(idx_or));

  auto type_id = lowerer.Owner().InternExpressionType(sel, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return hir::Expr{
      .type = *type_id,
      .data =
          hir::ElementSelectExpr{
              .base_value = base_id,
              .index = idx_id,
          },
      .span = span,
  };
}

template <ExprLowerer Lowerer>
auto LowerRangeSelectExpr(
    Lowerer& lowerer, WalkFrame frame,
    const slang::ast::RangeSelectExpression& sel, diag::SourceSpan span)
    -> diag::Result<hir::Expr> {
  if (!sel.value().type->isIntegral() && !sel.value().type->isUnpackedArray()) {
    return diag::Fail(
        span, diag::DiagCode::kUnsupportedExpressionForm,
        "a range select of a value that is neither integral nor an unpacked "
        "array is not yet supported");
  }

  auto base_or = lowerer.LowerExpr(sel.value(), frame);
  if (!base_or) return std::unexpected(std::move(base_or.error()));
  const hir::ExprId base_id = frame.Exprs().Add(*std::move(base_or));

  const WalkFrame bound_frame =
      sel.value().type->isQueue() ? frame.WithinQueueSelect() : frame;

  // A select bound lowers as an ordinary expression, the same faithful lowering
  // any operand gets. A genuinely constant bound (LRM 11.5.1) becomes a
  // constant expression the downstream optimizer folds; a genvar-dependent
  // bound stays a runtime read of the constructor's induction variable, since a
  // for-generate is a runtime constructor loop, not unrolled. The bound is
  // never collapsed to slang's elaboration-time constant here -- leaning on the
  // frontend's folding to stand in for lowering Lyra has not implemented would
  // hide the real gap.
  auto lower_bound =
      [&](const slang::ast::Expression& bound) -> diag::Result<hir::ExprId> {
    auto lowered = lowerer.LowerExpr(bound, bound_frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    return frame.Exprs().Add(*std::move(lowered));
  };

  auto left_res = lower_bound(sel.left());
  if (!left_res) return std::unexpected(std::move(left_res.error()));
  const hir::ExprId left_id = *left_res;

  auto right_res = lower_bound(sel.right());
  if (!right_res) return std::unexpected(std::move(right_res.error()));
  const hir::ExprId right_id = *right_res;

  hir::RangeBounds bounds = [&]() -> hir::RangeBounds {
    switch (sel.getSelectionKind()) {
      case slang::ast::RangeSelectionKind::Simple:
        return hir::RangeConstantBounds{
            .left_bound = left_id, .right_bound = right_id};
      case slang::ast::RangeSelectionKind::IndexedUp:
        return hir::RangeIndexedUpBounds{
            .base_index = left_id, .width = right_id};
      case slang::ast::RangeSelectionKind::IndexedDown:
        return hir::RangeIndexedDownBounds{
            .base_index = left_id, .width = right_id};
    }
    throw InternalError(
        "LowerRangeSelectExpr: unknown slang RangeSelectionKind");
  }();

  auto type_id = lowerer.Owner().InternExpressionType(sel, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return hir::Expr{
      .type = *type_id,
      .data =
          hir::RangeSelectExpr{
              .base_value = base_id,
              .bounds = std::move(bounds),
          },
      .span = span,
  };
}

template <ExprLowerer Lowerer>
auto LowerMemberAccessExpr(
    Lowerer& lowerer, WalkFrame frame,
    const slang::ast::MemberAccessExpression& sel, diag::SourceSpan span)
    -> diag::Result<hir::Expr> {
  // LRM 8.11: qualifying with `this` names the same member an unqualified name
  // reaches, so it resolves against the enclosing method's own receiver rather
  // than by evaluating a base -- there is no handle to evaluate.
  if (NamesCurrentInstance(sel.value())) {
    return LowerCurrentInstanceMember(
        lowerer.Owner(), frame, sel.member, *sel.type, span);
  }
  // A covergroup's options, or a member of them (LRM 19.7, 19.10).
  if (NamesCoverageOptions(sel)) {
    return LowerCoverageOptions(lowerer, frame, sel, span);
  }
  if (NamesCoverageOptions(sel.value())) {
    return LowerCoverageOption(lowerer, frame, sel, span);
  }
  auto base_or = lowerer.LowerExpr(sel.value(), frame);
  if (!base_or) return std::unexpected(std::move(base_or.error()));
  const hir::ExprId base_id = frame.Exprs().Add(*std::move(base_or));
  if (const auto* handle_type =
          sel.value()
              .type->getCanonicalType()
              .as_if<slang::ast::VirtualInterfaceType>()) {
    return LowerVirtualInterfaceMember(
        lowerer.Owner(), frame, base_id, *handle_type, sel.member, span);
  }
  auto type_id = lowerer.Owner().InternExpressionType(sel, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  if (sel.member.kind == slang::ast::SymbolKind::Field) {
    return hir::Expr{
        .type = *type_id,
        .data =
            hir::MemberAccessExpr{
                .base_value = base_id,
                .field_index = base::ComponentIndex{static_cast<std::uint32_t>(
                    sel.member.as<slang::ast::FieldSymbol>().fieldIndex)},
            },
        .span = span,
    };
  }
  if (sel.member.kind == slang::ast::SymbolKind::ClassProperty) {
    const auto& prop = sel.member.as<slang::ast::ClassPropertySymbol>();
    // LRM 8.9 permits reaching a static property through a handle
    // (`p.static_prop`), and LRM 8.3 says accessing a static member through a
    // null handle is legal because no per-instance dereference is required.
    // The lowered reference form carries no receiver -- a type-associated
    // property has no per-instance context to reach -- so the base handle
    // expression `p` is not retained here; nothing downstream would consume
    // it, and fabricating a receiver to stand in for "no instance" would
    // conflict with the receiver-of-instance-methods-only rule.
    if (prop.lifetime == slang::ast::VariableLifetime::Static) {
      auto property =
          lowerer.Owner().ResolveStaticPropertyTarget(frame, prop, span);
      if (!property) return std::unexpected(std::move(property.error()));
      return hir::MakeValueTargetRefExpr(*property, *type_id, span);
    }
    const auto& declaring_class =
        prop.getParentScope()->asSymbol().as<slang::ast::ClassType>();
    auto target =
        lowerer.Owner().MakeClassPropertyTarget(declaring_class, prop, span);
    if (!target) {
      return std::unexpected(std::move(target.error()));
    }
    // A reference reads the storage it reaches, which for the variable of a
    // covergroup extending a base's is the base's (LRM 19.4.1).
    if (const auto* held = InheritedCovergroupProperty(prop)) {
      type_id = lowerer.Owner().InternType(held->getType(), span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
    }
    return hir::Expr{
        .type = *type_id,
        .data =
            hir::ClassPropertyAccessExpr{
                .base_value = base_id, .target = *std::move(target)},
        .span = span,
    };
  }
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedExpressionForm,
      "a member access naming neither a structure member nor a class "
      "property is not yet supported");
}

// One concrete instantiation per pass class; the templates are defined here so
// the dispatchers in lower.cpp link against the symbols emitted in this file.
template auto LowerElementSelectExpr(
    ProcessLowerer&, WalkFrame, const slang::ast::ElementSelectExpression&,
    diag::SourceSpan) -> diag::Result<hir::Expr>;
template auto LowerElementSelectExpr(
    DriveTargetLowerer&, WalkFrame, const slang::ast::ElementSelectExpression&,
    diag::SourceSpan) -> diag::Result<hir::Expr>;
template auto LowerElementSelectExpr(
    StructuralScopeLowerer&, WalkFrame,
    const slang::ast::ElementSelectExpression&, diag::SourceSpan)
    -> diag::Result<hir::Expr>;
template auto LowerRangeSelectExpr(
    ProcessLowerer&, WalkFrame, const slang::ast::RangeSelectExpression&,
    diag::SourceSpan) -> diag::Result<hir::Expr>;
template auto LowerRangeSelectExpr(
    DriveTargetLowerer&, WalkFrame, const slang::ast::RangeSelectExpression&,
    diag::SourceSpan) -> diag::Result<hir::Expr>;
template auto LowerRangeSelectExpr(
    StructuralScopeLowerer&, WalkFrame,
    const slang::ast::RangeSelectExpression&, diag::SourceSpan)
    -> diag::Result<hir::Expr>;
template auto LowerMemberAccessExpr(
    ProcessLowerer&, WalkFrame, const slang::ast::MemberAccessExpression&,
    diag::SourceSpan) -> diag::Result<hir::Expr>;
template auto LowerMemberAccessExpr(
    StructuralScopeLowerer&, WalkFrame,
    const slang::ast::MemberAccessExpression&, diag::SourceSpan)
    -> diag::Result<hir::Expr>;

}  // namespace lyra::lowering::ast_to_hir

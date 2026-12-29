#include "lyra/lowering/ast_to_hir/expression/selects.hpp"

#include <algorithm>
#include <cstdint>
#include <expected>
#include <optional>
#include <utility>

#include <slang/ast/Expression.h>
#include <slang/ast/expressions/LiteralExpressions.h>
#include <slang/ast/expressions/SelectExpressions.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/ast/types/Type.h>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/elaboration_constant_id.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/range_bounds.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_access.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_decl.hpp"
#include "lyra/lowering/ast_to_hir/expression/drive_target.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/expression/references.hpp"
#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"
#include "lyra/lowering/ast_to_hir/expression/virtual_interface.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace lyra::lowering::ast_to_hir {

// LRM 7.10.1: `$` in a queue index or slice bound denotes the last element of
// the queue the select is taken from. Which queue that is follows from where
// the `$` stands, so it is stated as a leaf and names none; outside a queue
// select `$` has no value. One standing as a bound of a value range (LRM
// 11.4.13) is no value either and is settled with the range, so it never
// reaches here.
auto LowerUnboundedLiteralProc(
    ProcessLowerer& proc, WalkFrame frame, source::Span span)
    -> diag::Result<hir::Expr> {
  if (!frame.within_queue_select) {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
        "'$' is not yet supported except as a queue index, a slice bound, or "
        "a bound of a value range");
  }
  return hir::Expr{
      .type = proc.Owner().Unit().builtins.int_type,
      .data = hir::PrimaryExpr{.data = hir::QueueLastIndex{}},
      .span = frame.InternSpan(span)};
}

namespace {

// The frame an index or a bound naming part of `base` is lowered in: within a
// select of a queue, `$` names its last element (LRM 7.10.1).
auto WithinSelectOf(WalkFrame frame, const slang::ast::Expression& base)
    -> WalkFrame {
  return base.type->isQueue() ? frame.WithinQueueSelect() : frame;
}

// The type an index of `index_type` is moved to HIR's numbering at: signed,
// and a bit wider than the wider of it and `int`, so that taking an `int`
// from any index of it wraps for none, and four-state where it is, so that an
// unknown index stays one (LRM 11.4.3, 11.5.1).
auto RenumberedIndexType(
    UnitLowerer& unit_lowerer, const slang::ast::Type& index_type)
    -> hir::TypeId {
  constexpr std::int64_t kIntWidth = 32;
  const std::int64_t width =
      std::max(static_cast<std::int64_t>(index_type.getBitWidth()), kIntWidth) +
      1;
  const hir::BuiltinHirTypes& builtins = unit_lowerer.Unit().builtins;
  return unit_lowerer.Unit().types.Intern(
      hir::Type{hir::PackedArrayType{
          .dim = hir::PackedRange{.left = width - 1, .right = 0},
          .element_type = index_type.isFourState() ? builtins.scalar_logic
                                                   : builtins.scalar_bit,
          .signedness = hir::Signedness::kSigned}});
}

}  // namespace

auto ElaborationConstant(
    const WalkFrame& frame, const hir::BuiltinHirTypes& builtins,
    std::int64_t bound, source::Span span) -> hir::Expr {
  const auto value = static_cast<std::int32_t>(bound);
  if (frame.elaboration_constants == nullptr) {
    return hir::MakeIntLiteral(
        value, builtins.int_type, frame.InternSpan(span));
  }
  const hir::ElaborationConstantId constant{
      static_cast<std::uint32_t>(frame.elaboration_constants->size())};
  frame.elaboration_constants->push_back(value);
  return hir::Expr{
      .type = builtins.int_type,
      .data = hir::ElaborationConstantExpr{.constant = constant},
      .span = frame.InternSpan(span)};
}

template <ExprLowerer Lowerer>
auto LowerIndex(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::Expression& base,
    const slang::ast::Expression& index, source::Span span)
    -> diag::Result<hir::Expr> {
  if (!IsNumberedFromZero(base)) {
    return lowerer.LowerExpr(index, WithinSelectOf(frame, base));
  }
  const std::int64_t lowest = base.type->getFixedRange().lower();
  UnitLowerer& unit_lowerer = lowerer.Owner();
  const hir::BuiltinHirTypes& builtins = unit_lowerer.Unit().builtins;
  if (const auto* built = index.as_if<slang::ast::IntegerLiteral>();
      built != nullptr && built->isCompilerGenerated) {
    const std::optional<std::int64_t> written =
        built->getValue().as<std::int64_t>();
    if (!written.has_value()) {
      throw InternalError(
          "LowerIndex: an index the front end built holds no int -- please "
          "report this as a bug");
    }
    return hir::MakeIntLiteral(
        *written - lowest, builtins.int_type, frame.InternSpan(span));
  }
  auto written = lowerer.LowerExpr(index, frame);
  if (!written) return std::unexpected(std::move(written.error()));
  const hir::TypeId renumbered = RenumberedIndexType(unit_lowerer, *index.type);
  const hir::ExprId moved = frame.Exprs().Add(
      hir::MakeImplicitConversionExpr(
          frame.Exprs().Add(*std::move(written)), renumbered,
          frame.InternSpan(span)));
  const hir::ExprId by = frame.Exprs().Add(
      hir::MakeImplicitConversionExpr(
          frame.Exprs().Add(ElaborationConstant(frame, builtins, lowest, span)),
          renumbered, frame.InternSpan(span)));
  return hir::Expr{
      .type = renumbered,
      .data =
          hir::BinaryExpr{.op = hir::BinaryOp::kSub, .lhs = moved, .rhs = by},
      .span = frame.InternSpan(span)};
}

template <ExprLowerer Lowerer>
auto LowerRangeBounds(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::Expression& base,
    const slang::ast::RangeSelectExpression& range, source::Span span)
    -> diag::Result<hir::RangeBounds> {
  const auto index =
      [&](const slang::ast::Expression& bound) -> diag::Result<hir::ExprId> {
    auto lowered = LowerIndex(lowerer, frame, base, bound, span);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    return frame.Exprs().Add(*std::move(lowered));
  };
  auto left = index(range.left());
  if (!left) return std::unexpected(std::move(left.error()));
  // A width counts elements and names none (LRM 11.5.1).
  const auto lower_width = [&]() -> diag::Result<hir::ExprId> {
    auto width = lowerer.LowerExpr(range.right(), WithinSelectOf(frame, base));
    if (!width) return std::unexpected(std::move(width.error()));
    return frame.Exprs().Add(*std::move(width));
  };
  switch (range.getSelectionKind()) {
    case slang::ast::RangeSelectionKind::Simple: {
      auto right = index(range.right());
      if (!right) return std::unexpected(std::move(right.error()));
      return hir::RangeConstantBounds{
          .left_bound = *left, .right_bound = *right};
    }
    case slang::ast::RangeSelectionKind::IndexedUp: {
      auto width = lower_width();
      if (!width) return std::unexpected(std::move(width.error()));
      return hir::RangeIndexedUpBounds{.base_index = *left, .width = *width};
    }
    case slang::ast::RangeSelectionKind::IndexedDown: {
      auto width = lower_width();
      if (!width) return std::unexpected(std::move(width.error()));
      return hir::RangeIndexedDownBounds{.base_index = *left, .width = *width};
    }
  }
  throw InternalError("LowerRangeBounds: unknown slang RangeSelectionKind");
}

// The string base realizes as a `getc` query at HIR -> MIR (LRM 6.16.3); the
// queue base ($-index handling) is dynamic-only. slang rejects an element of a
// dynamic type outside procedural code, so those operands never arrive in a
// structural scope -- the guard and the marking of a queue select are uniform
// and the dynamic branches are simply dead there.
template <ExprLowerer Lowerer>
auto LowerElementSelectExpr(
    Lowerer& lowerer, WalkFrame frame,
    const slang::ast::ElementSelectExpression& sel, source::Span span)
    -> diag::Result<hir::Expr> {
  const auto& base_canonical = sel.value().type->getCanonicalType();
  if (!base_canonical.isString() && !sel.value().type->isIntegral() &&
      !sel.value().type->isUnpackedArray()) {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
        "an element select of a value that is not integral, a string, or an "
        "unpacked array is not yet supported");
  }
  auto base_or = lowerer.LowerExpr(sel.value(), frame);
  if (!base_or) return std::unexpected(std::move(base_or.error()));
  const hir::ExprId base_id = frame.Exprs().Add(*std::move(base_or));

  auto index = LowerIndex(lowerer, frame, sel.value(), sel.selector(), span);
  if (!index) return std::unexpected(std::move(index.error()));
  const hir::ExprId index_id = frame.Exprs().Add(*std::move(index));

  auto type_id = lowerer.Owner().InternExpressionType(sel, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return hir::Expr{
      .type = *type_id,
      .data =
          hir::ElementSelectExpr{
              .base_value = base_id,
              .index = index_id,
          },
      .span = frame.InternSpan(span),
  };
}

template <ExprLowerer Lowerer>
auto LowerRangeSelectExpr(
    Lowerer& lowerer, WalkFrame frame,
    const slang::ast::RangeSelectExpression& sel, source::Span span)
    -> diag::Result<hir::Expr> {
  if (!sel.value().type->isIntegral() && !sel.value().type->isUnpackedArray()) {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
        "a range select of a value that is neither integral nor an unpacked "
        "array is not yet supported");
  }

  auto base_or = lowerer.LowerExpr(sel.value(), frame);
  if (!base_or) return std::unexpected(std::move(base_or.error()));
  const hir::ExprId base_id = frame.Exprs().Add(*std::move(base_or));

  auto bounds = LowerRangeBounds(lowerer, frame, sel.value(), sel, span);
  if (!bounds) return std::unexpected(std::move(bounds.error()));

  auto type_id = lowerer.Owner().InternExpressionType(sel, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return hir::Expr{
      .type = *type_id,
      .data =
          hir::RangeSelectExpr{
              .base_value = base_id,
              .bounds = *std::move(bounds),
          },
      .span = frame.InternSpan(span),
  };
}

namespace {

// Whether `member` is one the class holds rather than each object: a static
// property (LRM 8.9) or a value parameter of its specialization (LRM 8.5,
// 8.25).
auto IsStaticMember(const slang::ast::Symbol& member) -> bool {
  if (member.kind == slang::ast::SymbolKind::Parameter) return true;
  const auto* prop = member.as_if<slang::ast::ClassPropertySymbol>();
  return prop != nullptr &&
         prop->lifetime == slang::ast::VariableLifetime::Static;
}

}  // namespace

template <ExprLowerer Lowerer>
auto LowerMemberAccessExpr(
    Lowerer& lowerer, WalkFrame frame,
    const slang::ast::MemberAccessExpression& sel, source::Span span)
    -> diag::Result<hir::Expr> {
  // LRM 8.11: qualifying with `this` names the same member an unqualified name
  // reaches, so it resolves against the enclosing method's own receiver rather
  // than by evaluating a base -- there is no handle to evaluate.
  if (NamesCurrentInstance(sel.value())) {
    return LowerImplicitMemberExpr(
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
        lowerer.Owner(), frame, base_id, *handle_type, sel.member, *sel.type,
        span);
  }
  if (IsStaticMember(sel.member)) {
    auto member = LowerImplicitMemberExpr(
        lowerer.Owner(), frame, sel.member, *sel.type, span);
    if (!member) return std::unexpected(std::move(member.error()));
    const hir::TypeId member_type = member->type;
    return hir::MakeStaticMemberAccessExpr(
        base_id, frame.Exprs().Add(*std::move(member)), member_type,
        frame.InternSpan(span));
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
        .span = frame.InternSpan(span),
    };
  }
  if (sel.member.kind == slang::ast::SymbolKind::ClassProperty) {
    const auto& prop = sel.member.as<slang::ast::ClassPropertySymbol>();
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
        .span = frame.InternSpan(span),
    };
  }
  return diag::Fail(
      frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
      "a member access naming neither a structure member nor a class "
      "property is not yet supported");
}

// One concrete instantiation per pass class; the templates are defined here so
// the dispatchers in lower.cpp link against the symbols emitted in this file.
template auto LowerElementSelectExpr(
    ProcessLowerer&, WalkFrame, const slang::ast::ElementSelectExpression&,
    source::Span) -> diag::Result<hir::Expr>;
template auto LowerElementSelectExpr(
    DriveTargetLowerer&, WalkFrame, const slang::ast::ElementSelectExpression&,
    source::Span) -> diag::Result<hir::Expr>;
template auto LowerElementSelectExpr(
    StructuralScopeLowerer&, WalkFrame,
    const slang::ast::ElementSelectExpression&, source::Span)
    -> diag::Result<hir::Expr>;
template auto LowerRangeSelectExpr(
    ProcessLowerer&, WalkFrame, const slang::ast::RangeSelectExpression&,
    source::Span) -> diag::Result<hir::Expr>;
template auto LowerRangeSelectExpr(
    DriveTargetLowerer&, WalkFrame, const slang::ast::RangeSelectExpression&,
    source::Span) -> diag::Result<hir::Expr>;
template auto LowerRangeSelectExpr(
    StructuralScopeLowerer&, WalkFrame,
    const slang::ast::RangeSelectExpression&, source::Span)
    -> diag::Result<hir::Expr>;
template auto LowerMemberAccessExpr(
    ProcessLowerer&, WalkFrame, const slang::ast::MemberAccessExpression&,
    source::Span) -> diag::Result<hir::Expr>;
template auto LowerMemberAccessExpr(
    StructuralScopeLowerer&, WalkFrame,
    const slang::ast::MemberAccessExpression&, source::Span)
    -> diag::Result<hir::Expr>;
template auto LowerIndex(
    ProcessLowerer&, WalkFrame, const slang::ast::Expression&,
    const slang::ast::Expression&, source::Span) -> diag::Result<hir::Expr>;
template auto LowerIndex(
    StructuralScopeLowerer&, WalkFrame, const slang::ast::Expression&,
    const slang::ast::Expression&, source::Span) -> diag::Result<hir::Expr>;
template auto LowerRangeBounds(
    ProcessLowerer&, WalkFrame, const slang::ast::Expression&,
    const slang::ast::RangeSelectExpression&, source::Span)
    -> diag::Result<hir::RangeBounds>;
template auto LowerRangeBounds(
    StructuralScopeLowerer&, WalkFrame, const slang::ast::Expression&,
    const slang::ast::RangeSelectExpression&, source::Span)
    -> diag::Result<hir::RangeBounds>;

}  // namespace lyra::lowering::ast_to_hir

#include "lyra/lowering/hir_to_mir/value_range.hpp"

#include <array>
#include <expected>
#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/real_literal.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

auto Binary(
    const mir::CompilationUnit& unit, mir::Builder block, hir::BinaryOp op,
    mir::ExprId lhs, mir::ExprId rhs, mir::TypeId type) -> mir::ExprId {
  return block.Add(BuildMirBinaryExpr(unit, block, op, lhs, rhs, type));
}

// Whether `lhs` is below `rhs`, both of one type, as a condition: false where
// the comparison is unknown.
auto Below(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId lhs,
    mir::ExprId rhs) -> mir::ExprId {
  const mir::TypeId type = block.Get(lhs).type;
  return ReduceToCondition(
      unit, block,
      Binary(
          unit, block, hir::BinaryOp::kLessThan, lhs, rhs,
          mir::OneBitAnswerType(unit, std::array{type, type})));
}

auto Chosen(
    mir::Builder block, mir::ExprId condition, mir::ExprId then_value,
    mir::ExprId else_value) -> mir::ExprId {
  const mir::TypeId type = block.Get(then_value).type;
  return block.Add(
      mir::Expr{
          .data =
              mir::ConditionalExpr{
                  .condition = condition,
                  .then_value = then_value,
                  .else_value = else_value},
          .type = type});
}

// The real `value` at the integral type `type`, its fraction dropped toward
// zero (LRM 11.4.13).
auto Truncated(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::ExprId value,
    mir::TypeId type) -> mir::ExprId {
  mir::Builder block = frame.Builder();
  const mir::ExprId held = EvaluatedOnce(frame, value);
  const mir::TypeId real = block.Get(held).type;
  const auto whole = [&](support::BuiltinFn toward) {
    return block.Add(
        mir::Expr{
            .data =
                mir::CallExpr{
                    .callee = mir::Direct{.target = toward, .receiver = held},
                    .arguments = {}},
            .type = real});
  };
  const mir::ExprId negative =
      Below(unit, block, held, BuildRealLiteral(unit, block, real, 0.0));
  return ConvertToType(
      unit, block,
      Chosen(
          block, negative, whole(support::BuiltinFn::kCeil),
          whole(support::BuiltinFn::kFloor)),
      type);
}

// The range from `center` less `spread` to `center` plus it, at the center's
// type, the two bounds swapped where the upper comes out below the lower (LRM
// 11.4.13); where that comparison is unknown they stay as they came out.
auto RangeAroundCenter(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::ExprId center, mir::ExprId spread) -> ValueRangeBounds {
  mir::Builder block = frame.Builder();
  const mir::TypeId type = block.Get(center).type;
  spread = EvaluatedOnce(frame, spread);
  const mir::ExprId lower = EvaluatedOnce(
      frame, Binary(unit, block, hir::BinaryOp::kSub, center, spread, type));
  const mir::ExprId upper = EvaluatedOnce(
      frame, Binary(unit, block, hir::BinaryOp::kAdd, center, spread, type));
  const mir::ExprId reversed =
      EvaluatedOnce(frame, Below(unit, block, upper, lower));
  return ValueRangeBounds{
      .lo = Chosen(block, reversed, upper, lower),
      .hi = Chosen(block, reversed, lower, upper)};
}

}  // namespace

auto ToleranceAtCenterType(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::TypeId center_type, mir::ExprId tolerance) -> mir::ExprId {
  mir::Builder block = frame.Builder();
  if (unit.types.Get(center_type).IsIntegral() &&
      unit.types.Get(block.Get(tolerance).type).Is<mir::RealType>()) {
    return Truncated(unit, frame, tolerance, center_type);
  }
  return ConvertToType(unit, block, tolerance, center_type);
}

template <ExprLowerer Lowerer>
auto LowerValueRange(
    Lowerer& lowerer, WalkFrame frame, const hir::ValueRangeExpr& range)
    -> diag::Result<ValueRangeBounds> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const auto lower = [&](hir::ExprId id) -> diag::Result<mir::ExprId> {
    auto lowered = lowerer.LowerExpr(lowerer.HirExprs().Get(id), frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    return block.AsValue(unit.types, block.Add(*std::move(lowered)));
  };
  const auto bound = [&](const std::optional<hir::ExprId>& written)
      -> diag::Result<std::optional<mir::ExprId>> {
    if (!written.has_value()) return std::nullopt;
    return lower(*written);
  };
  const auto center_of = [&](hir::ExprId written) -> diag::Result<mir::ExprId> {
    auto center = lower(written);
    if (!center) return center;
    return EvaluatedOnce(frame, *center);
  };
  return std::visit(
      Overloaded{
          [&](const hir::SimpleValueRange& r)
              -> diag::Result<ValueRangeBounds> {
            auto lo = bound(r.lo);
            if (!lo) return std::unexpected(std::move(lo.error()));
            auto hi = bound(r.hi);
            if (!hi) return std::unexpected(std::move(hi.error()));
            return ValueRangeBounds{.lo = *lo, .hi = *hi};
          },
          [&](const hir::AbsoluteToleranceRange& r)
              -> diag::Result<ValueRangeBounds> {
            auto center = center_of(r.center);
            if (!center) return std::unexpected(std::move(center.error()));
            auto tolerance = lower(r.tolerance);
            if (!tolerance) {
              return std::unexpected(std::move(tolerance.error()));
            }
            return RangeAroundCenter(
                unit, frame, *center,
                ToleranceAtCenterType(
                    unit, frame, block.Get(*center).type, *tolerance));
          },
          [&](const hir::RelativeToleranceRange& r)
              -> diag::Result<ValueRangeBounds> {
            auto center = center_of(r.center);
            if (!center) return std::unexpected(std::move(center.error()));
            auto tolerance = lower(r.tolerance);
            if (!tolerance) {
              return std::unexpected(std::move(tolerance.error()));
            }
            const mir::TypeId product =
                lowerer.Owner().TranslateType(r.product_type);
            const mir::ExprId scaled = Binary(
                unit, block, hir::BinaryOp::kMul,
                ConvertToPropagatedType(unit, block, *center, product),
                ConvertToPropagatedType(unit, block, *tolerance, product),
                product);
            const mir::TypeId real = unit.builtins.real;
            const mir::ExprId spread = Binary(
                unit, block, hir::BinaryOp::kDiv,
                ConvertToType(unit, block, scaled, real),
                BuildRealLiteral(unit, block, real, 100.0), real);
            return RangeAroundCenter(
                unit, frame, *center,
                ToleranceAtCenterType(
                    unit, frame, block.Get(*center).type, spread));
          }},
      range.form);
}

template auto LowerValueRange(
    ProcessLowerer&, WalkFrame, const hir::ValueRangeExpr&)
    -> diag::Result<ValueRangeBounds>;
template auto LowerValueRange(
    const StructuralScopeLowerer&, WalkFrame, const hir::ValueRangeExpr&)
    -> diag::Result<ValueRangeBounds>;

}  // namespace lyra::lowering::hir_to_mir

#include "lyra/lowering/hir_to_mir/value_range.hpp"

#include <array>
#include <expected>
#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/evaluation_domain.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/real_literal.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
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

// The real `value` at the integral type `type`, its fraction dropped toward
// zero (LRM 11.4.13).
auto Truncated(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::ExprId value,
    mir::TypeId type) -> mir::ExprId {
  const ConcreteDomain domain(unit, frame);
  mir::Builder block = frame.Builder();
  const mir::ExprId held = domain.Held(value);
  const mir::TypeId real = block.Get(held).type;
  const auto whole = [&](support::BuiltinFn toward) {
    return block.Add(
        mir::MakeCallExpr(
            mir::Direct{.target = toward, .receiver = held}, {}, real));
  };
  const mir::ExprId negative =
      Below(unit, block, held, BuildRealLiteral(unit, block, real, 0.0));
  return ConvertToType(
      unit, block,
      domain.Chosen(
          negative, whole(support::BuiltinFn::kCeil),
          whole(support::BuiltinFn::kFloor)),
      type);
}

}  // namespace

template <typename Domain>
auto RangeAroundCenter(
    const mir::CompilationUnit& unit, const Domain& domain,
    typename Domain::Operand center, typename Domain::Operand spread)
    -> diag::Result<ValueRangeBounds<typename Domain::Operand>> {
  using Operand = typename Domain::Operand;
  const mir::TypeId type = domain.TypeOf(center);
  const auto held = [&](hir::BinaryOp op, Operand lhs, Operand rhs,
                        mir::TypeId answer_type) -> diag::Result<Operand> {
    auto answer = domain.Binary(op, lhs, rhs, answer_type);
    if (!answer) return std::unexpected(std::move(answer.error()));
    return domain.Held(domain.Add(*std::move(answer)));
  };
  spread = domain.Held(spread);
  auto lower = held(hir::BinaryOp::kSub, center, spread, type);
  if (!lower) return std::unexpected(std::move(lower.error()));
  auto upper = held(hir::BinaryOp::kAdd, center, spread, type);
  if (!upper) return std::unexpected(std::move(upper.error()));
  auto below = domain.Binary(
      hir::BinaryOp::kLessThan, *upper, *lower,
      mir::OneBitAnswerType(unit, std::array{type, type}));
  if (!below) return std::unexpected(std::move(below.error()));
  const Operand reversed =
      domain.Held(domain.Condition(domain.Add(*std::move(below))));
  return ValueRangeBounds<Operand>{
      .lo = domain.Chosen(reversed, *upper, *lower),
      .hi = domain.Chosen(reversed, *lower, *upper)};
}

template auto RangeAroundCenter(
    const mir::CompilationUnit&, const ConcreteDomain&, mir::ExprId,
    mir::ExprId) -> diag::Result<ValueRangeBounds<mir::ExprId>>;
template auto RangeAroundCenter(
    const mir::CompilationUnit&, const SymbolicDomain&, SymbolicValue,
    SymbolicValue) -> diag::Result<ValueRangeBounds<SymbolicValue>>;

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
auto ValueRangeBoundsOf(
    Lowerer& lowerer, WalkFrame frame, const hir::ValueRangeExpr& range)
    -> diag::Result<ValueRangeBounds<mir::ExprId>> {
  using Bounds = ValueRangeBounds<mir::ExprId>;
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const ConcreteDomain domain(unit, frame);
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
    return domain.Held(*center);
  };
  return std::visit(
      Overloaded{
          [&](const hir::SimpleValueRange& r) -> diag::Result<Bounds> {
            auto lo = bound(r.lo);
            if (!lo) return std::unexpected(std::move(lo.error()));
            auto hi = bound(r.hi);
            if (!hi) return std::unexpected(std::move(hi.error()));
            return Bounds{.lo = *lo, .hi = *hi};
          },
          [&](const hir::AbsoluteToleranceRange& r) -> diag::Result<Bounds> {
            auto center = center_of(r.center);
            if (!center) return std::unexpected(std::move(center.error()));
            auto tolerance = lower(r.tolerance);
            if (!tolerance) {
              return std::unexpected(std::move(tolerance.error()));
            }
            return RangeAroundCenter(
                unit, domain, *center,
                ToleranceAtCenterType(
                    unit, frame, block.Get(*center).type, *tolerance));
          },
          [&](const hir::RelativeToleranceRange& r) -> diag::Result<Bounds> {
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
                unit, domain, *center,
                ToleranceAtCenterType(
                    unit, frame, block.Get(*center).type, spread));
          }},
      range.form);
}

template auto ValueRangeBoundsOf(
    ProcessLowerer&, WalkFrame, const hir::ValueRangeExpr&)
    -> diag::Result<ValueRangeBounds<mir::ExprId>>;
template auto ValueRangeBoundsOf(
    const StructuralScopeLowerer&, WalkFrame, const hir::ValueRangeExpr&)
    -> diag::Result<ValueRangeBounds<mir::ExprId>>;

}  // namespace lyra::lowering::hir_to_mir

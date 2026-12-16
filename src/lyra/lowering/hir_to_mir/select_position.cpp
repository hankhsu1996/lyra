#include "lyra/lowering/hir_to_mir/select_position.hpp"

#include <cstdint>
#include <optional>

#include "lyra/hir/position_map.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

auto PositionType(const mir::CompilationUnit& unit) -> mir::TypeId {
  return mir::PositionType(unit.types);
}

auto Arithmetic(
    const mir::CompilationUnit& unit, mir::Builder block, mir::BinaryOp op,
    mir::ExprId lhs, mir::ExprId rhs) -> mir::ExprId {
  const mir::TypeId type = PositionType(unit);
  return block.Add(mir::MakeBinary(unit, block.Body(), op, lhs, rhs, type));
}

// Positions as the program computes them: values of the position type.
class PositionArithmetic {
 public:
  PositionArithmetic(const mir::CompilationUnit& unit, mir::Builder block)
      : unit_(&unit), block_(block) {
  }

  [[nodiscard]] auto Constant(std::int64_t position) const -> mir::ExprId {
    return BuildConstantPosition(*unit_, block_, position);
  }
  [[nodiscard]] auto Subtract(mir::ExprId lhs, mir::ExprId rhs) const
      -> mir::ExprId {
    return Arithmetic(*unit_, block_, mir::BinaryOp::kSub, lhs, rhs);
  }
  [[nodiscard]] auto Multiply(mir::ExprId lhs, mir::ExprId rhs) const
      -> mir::ExprId {
    return Arithmetic(*unit_, block_, mir::BinaryOp::kMul, lhs, rhs);
  }
  [[nodiscard]] auto Add(mir::ExprId lhs, mir::ExprId rhs) const
      -> mir::ExprId {
    return Arithmetic(*unit_, block_, mir::BinaryOp::kAdd, lhs, rhs);
  }

 private:
  const mir::CompilationUnit* unit_;
  mir::Builder block_;
};

}  // namespace

auto BuildOrdinalPosition(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId ordinal)
    -> mir::ExprId {
  const mir::TypeId type = PositionType(unit);
  if (block.Get(ordinal).type == type) {
    return ordinal;
  }
  return block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kToPosition, std::nullopt,
          {ordinal}, type));
}

auto BuildPositionSum(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId base,
    mir::ExprId offset) -> mir::ExprId {
  const mir::ExprId lhs = BuildOrdinalPosition(unit, block, base);
  const mir::ExprId rhs = BuildOrdinalPosition(unit, block, offset);
  return Arithmetic(unit, block, mir::BinaryOp::kAdd, lhs, rhs);
}

auto BuildConstantPosition(
    const mir::CompilationUnit& unit, mir::Builder block, std::int64_t position)
    -> mir::ExprId {
  return mir::BuildIntegralLiteral(
      unit, block, PositionType(unit),
      mir::IntegralConstant{
          .value_words = {static_cast<std::uint64_t>(position)},
          .state_words = {0}});
}

auto LeastSignificantBitType(
    const mir::CompilationUnit& unit, mir::TypeId value_type)
    -> std::optional<mir::TypeId> {
  const mir::Type& value = unit.types.Get(value_type);
  if (!value.IsIntegral()) {
    return std::nullopt;
  }
  return mir::PackedVectorOf(unit.types, 1, value.Integral().state_kind);
}

auto BuildLeastSignificantBit(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId value,
    mir::TypeId bit_type) -> mir::ExprId {
  const mir::ExprId lsb = mir::BuildIntegralLiteral(
      unit, block, PositionType(unit),
      mir::IntegralConstant{.value_words = {0}, .state_words = {0}});
  return block.Read(block.Slice(value, lsb, bit_type));
}

auto WrapIndexAsPosition(
    const mir::CompilationUnit& unit, mir::Builder block,
    const hir::PositionMap& map, mir::ExprId index, std::int64_t shift)
    -> mir::ExprId {
  return hir::PositionOfIndex(
      map, BuildOrdinalPosition(unit, block, index), shift,
      PositionArithmetic(unit, block));
}

auto BuildSpanEnd(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId start,
    mir::ExprId count, bool up) -> mir::ExprId {
  const mir::ExprId from = BuildOrdinalPosition(unit, block, start);
  const mir::ExprId lhs = BuildOrdinalPosition(unit, block, count);
  const mir::ExprId rhs = BuildConstantPosition(unit, block, 1);
  const mir::ExprId extent =
      Arithmetic(unit, block, mir::BinaryOp::kSub, lhs, rhs);
  return Arithmetic(
      unit, block, up ? mir::BinaryOp::kAdd : mir::BinaryOp::kSub, from,
      extent);
}

auto SliceCount(const mir::CompilationUnit& unit, mir::TypeId result_type)
    -> std::uint64_t {
  const mir::Type& result = unit.types.Get(result_type);
  return result.IsIntegral() ? result.Integral().bit_width
                             : result.Get<mir::UnpackedArrayType>().Size();
}

}  // namespace lyra::lowering::hir_to_mir

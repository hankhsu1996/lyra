#pragma once

#include <expected>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr_id.hpp"

namespace lyra::lowering::hir_to_mir {

// The instance an operand of a system task names, as the route that reaches
// its object -- a scope `$dumpvars` dumps, the element `$printtimescale`
// writes of (LRM 21.7.1.2, 20.4.2) -- and nothing where the operand is a value.
inline auto NamedInstance(const hir::Expr& operand)
    -> const hir::RoutedObjectRef* {
  const auto* primary = std::get_if<hir::PrimaryExpr>(&operand.data);
  return primary != nullptr ? std::get_if<hir::RoutedObjectRef>(&primary->data)
                            : nullptr;
}

// An operand of a system subroutine the runtime reads as text -- a file name,
// an open mode, a plusarg's name, a command line -- as the string it holds. The
// source may write a string or an integral value whose bytes are the
// characters (LRM 6.16), and these subroutines take either (LRM 21.3.1, 21.4,
// 21.6, 20.4.3).
template <ExprLowerer Lowerer>
auto BuildStringOperand(
    Lowerer& lowerer, const WalkFrame& frame, hir::ExprId operand)
    -> diag::Result<mir::ExprId> {
  auto lowered = lowerer.LowerExpr(lowerer.HirExprs().Get(operand), frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  mir::Builder block = frame.Builder();
  const auto& unit = lowerer.Owner().Unit();
  return ConvertToType(
      unit, block, block.Add(*std::move(lowered)), unit.builtins.string);
}

// An operand of a system subroutine the runtime keeps as a number of its own
// -- a descriptor, a position, a count, a setting -- as the machine integer the
// value holds, rather than as a value of the design.
template <ExprLowerer Lowerer>
auto BuildMachineIntOperand(
    Lowerer& lowerer, const WalkFrame& frame, hir::ExprId operand)
    -> diag::Result<mir::ExprId> {
  auto lowered = lowerer.LowerExpr(lowerer.HirExprs().Get(operand), frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  mir::Builder block = frame.Builder();
  return BuildToInt64Call(
      lowerer.Owner().Unit(), block, block.Add(*std::move(lowered)));
}

// Each of `operands` as such a machine integer, in the order they are written.
template <ExprLowerer Lowerer>
auto BuildMachineIntOperands(
    Lowerer& lowerer, const WalkFrame& frame,
    std::span<const hir::ExprId> operands)
    -> diag::Result<std::vector<mir::ExprId>> {
  std::vector<mir::ExprId> numbers;
  numbers.reserve(operands.size());
  for (const hir::ExprId operand : operands) {
    auto number = BuildMachineIntOperand(lowerer, frame, operand);
    if (!number) return std::unexpected(std::move(number.error()));
    numbers.push_back(*number);
  }
  return numbers;
}

}  // namespace lyra::lowering::hir_to_mir

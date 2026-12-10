#pragma once

#include <expected>
#include <utility>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr_id.hpp"

namespace lyra::lowering::hir_to_mir {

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

}  // namespace lyra::lowering::hir_to_mir

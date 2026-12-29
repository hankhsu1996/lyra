#include "lyra/lowering/hir_to_mir/concatenation.hpp"

#include <cstdint>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

auto JoinedBitsType(
    const mir::CompilationUnit& unit, const mir::Block& block,
    std::span<const mir::ExprId> operands) -> mir::TypeId {
  std::uint64_t width = 0;
  mir::IntegralStateKind state_kind = mir::IntegralStateKind::kTwoState;
  for (const mir::ExprId operand : operands) {
    const mir::IntegralType integral =
        unit.types.Get(block.exprs.Get(operand).type).Integral();
    width += integral.bit_width;
    if (integral.state_kind == mir::IntegralStateKind::kFourState) {
      state_kind = mir::IntegralStateKind::kFourState;
    }
  }
  return mir::PackedVectorOf(unit.types, width, state_kind);
}

auto BuildBitsJoin(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId joined,
    std::span<const mir::ExprId> operands) -> mir::ExprId {
  const mir::TypeId type = JoinedBitsType(unit, block.Body(), operands);
  block.AppendStmt(
      mir::LocalDeclStmt{
          .target = joined,
          .init = mir::BuildIntegralLiteral(
              unit, block, type, mir::IntegralConstant{})});
  // Each operand is written in the order the source lists it, below the one
  // before it, so the last takes the least significant bits.
  std::uint64_t above = unit.types.Get(type).Integral().bit_width;
  for (const mir::ExprId operand : operands) {
    const mir::TypeId operand_type = block.Get(operand).type;
    above -= unit.types.Get(operand_type).Integral().bit_width;
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(BuildStoreExpr(
                unit, block,
                AccessPath{
                    .owner = block.LocalPlace(joined, type),
                    .descent = {DescentStep{
                        .to =
                            StepToBits{
                                .start = BuildConstantPosition(
                                    unit, block,
                                    static_cast<std::int64_t>(above))},
                        .part_type = operand_type}}},
                operand))});
  }
  return block.ReadLocal(joined, type);
}

auto BuildBitsJoin(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    std::span<const mir::ExprId> operands) -> mir::ExprId {
  mir::Builder block = frame.Builder();
  return BuildBitsJoin(
      unit, block,
      frame.bindings->DeclareAnonymous(
          JoinedBitsType(unit, block.Body(), operands)),
      operands);
}

auto BuildStringJoin(
    const mir::CompilationUnit& unit, mir::Builder block,
    std::span<const mir::ExprId> operands) -> mir::ExprId {
  if (operands.empty()) {
    throw InternalError("BuildStringJoin: a join has at least one operand");
  }
  if (operands.size() == 1) {
    return operands.front();
  }
  const mir::TypeId view = unit.builtins.string_view;
  std::vector<mir::ExprId> views;
  views.reserve(operands.size());
  for (const mir::ExprId operand : operands) {
    views.push_back(block.Add(
        mir::MakeBuiltinCall(
            unit, block.Body(), support::BuiltinFn::kStringView, operand, {},
            view)));
  }
  return block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kConcatStrings, std::nullopt,
          {mir::BuildMachineArray(unit, block, view, std::move(views))},
          unit.builtins.string));
}

}  // namespace lyra::lowering::hir_to_mir

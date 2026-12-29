#include "lyra/lowering/hir_to_mir/assertion_control.hpp"

#include <cstdint>

#include "lyra/hir/procedural_scope.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

auto ReadAllowed(
    ProcessLowerer& process, const WalkFrame& frame,
    hir::ControlledAssertionId assertion) -> mir::LocalId {
  const mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::TypeId word = unit.builtins.machine_word;
  const mir::ExprId allowed = block.Add(
      mir::MakeCallExpr(
          mir::Direct{
              .target = support::BuiltinFn::kAssertionControlAllowed,
              .receiver = process.ControlPlace(frame, assertion)},
          {}, word));
  return DeclareLocal(frame, allowed);
}

auto Allows(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId allowed,
    std::uint64_t what) -> mir::ExprId {
  const mir::TypeId word = unit.builtins.machine_word;
  const auto literal = [&](std::uint64_t value) {
    return mir::BuildMachineWord(unit, block, value);
  };
  const mir::ExprId masked = block.Add(
      mir::MakeBinary(
          unit, block.Body(), mir::BinaryOp::kBitwiseAnd,
          block.ReadLocal(allowed, word), literal(what), word));
  return block.Add(
      mir::MakeBinary(
          unit, block.Body(), mir::BinaryOp::kInequality, masked, literal(0),
          unit.builtins.machine_bool));
}

}  // namespace lyra::lowering::hir_to_mir

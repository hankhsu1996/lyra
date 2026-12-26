#include "lyra/lowering/mir_to_lir/cfg.hpp"

#include <cstdint>
#include <optional>
#include <utility>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/lir/function.hpp"

namespace lyra::lowering::mir_to_lir {

auto Cfg::Start(bool is_cleanup) -> lir::BlockId {
  const lir::BlockId id{static_cast<std::uint32_t>(blocks_.size())};
  blocks_.push_back(
      OpenBlock{.instrs = {}, .terminator = {}, .is_cleanup = is_cleanup});
  return id;
}

auto Cfg::StartNewBlock() -> lir::BlockId {
  return Start(false);
}

auto Cfg::StartNewCleanupBlock() -> lir::BlockId {
  return Start(true);
}

auto Cfg::TakeBackIfEmpty(lir::BlockId block) -> bool {
  const OpenBlock& started = blocks_.at(block.value);
  if (blocks_.size() != block.value + 1 || !started.instrs.empty() ||
      started.terminator.has_value()) {
    return false;
  }
  blocks_.pop_back();
  return true;
}

void Cfg::Push(lir::BlockId block, lir::Instr instr) {
  blocks_.at(block.value).instrs.push_back(std::move(instr));
}

void Cfg::Terminate(lir::BlockId block, lir::Terminator terminator) {
  std::optional<lir::Terminator>& leaves = blocks_.at(block.value).terminator;
  if (leaves.has_value()) {
    throw InternalError(
        "mir_to_lir: a block states two ways out -- please report this as a "
        "bug");
  }
  leaves = std::move(terminator);
}

auto Cfg::IsCleanup(lir::BlockId block) const -> bool {
  return blocks_.at(block.value).is_cleanup;
}

auto Cfg::IsTerminated(lir::BlockId block) const -> bool {
  return blocks_.at(block.value).terminator.has_value();
}

auto Cfg::Finish() && -> base::Arena<lir::BasicBlock, lir::BlockId> {
  base::Arena<lir::BasicBlock, lir::BlockId> finished;
  for (OpenBlock& block : blocks_) {
    if (!block.terminator.has_value()) {
      throw InternalError(
          "mir_to_lir: a body leaves a block with no way out -- please report "
          "this as a bug");
    }
    finished.Add(
        lir::BasicBlock{
            .instrs = std::move(block.instrs),
            .terminator = *std::move(block.terminator),
            .is_cleanup = block.is_cleanup});
  }
  return finished;
}

}  // namespace lyra::lowering::mir_to_lir

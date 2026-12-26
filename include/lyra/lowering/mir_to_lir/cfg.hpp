#pragma once

#include <optional>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/lir/function.hpp"

namespace lyra::lowering::mir_to_lir {

// The control-flow graph of a body while it is being built, as rustc's MIR
// builder keeps one. A lowering reaches a block's instructions well before it
// knows how control leaves it, so what a block accumulates here is not yet a
// basic block; `Finish` hands over the pool of them once each has its way out.
class Cfg {
 public:
  auto StartNewBlock() -> lir::BlockId;
  // Starts a block reached only by unwinding.
  auto StartNewCleanupBlock() -> lir::BlockId;
  // Takes back `block` where it is the last one started and nothing was put in
  // it, and answers whether it did. Nothing may name it yet.
  auto TakeBackIfEmpty(lir::BlockId block) -> bool;

  void Push(lir::BlockId block, lir::Instr instr);
  // States how control leaves `block`, once.
  void Terminate(lir::BlockId block, lir::Terminator terminator);

  [[nodiscard]] auto IsCleanup(lir::BlockId block) const -> bool;
  [[nodiscard]] auto IsTerminated(lir::BlockId block) const -> bool;

  // The blocks, each under the identity it was started with.
  auto Finish() && -> base::Arena<lir::BasicBlock, lir::BlockId>;

 private:
  struct OpenBlock {
    std::vector<lir::Instr> instrs;
    std::optional<lir::Terminator> terminator;
    bool is_cleanup = false;
  };

  auto Start(bool is_cleanup) -> lir::BlockId;

  std::vector<OpenBlock> blocks_;
};

}  // namespace lyra::lowering::mir_to_lir

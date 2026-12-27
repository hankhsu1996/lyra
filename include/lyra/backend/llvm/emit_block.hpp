#pragma once

#include <llvm/IR/IRBuilder.h>

namespace llvm {
class BasicBlock;
}  // namespace llvm

namespace lyra::backend::llvm_backend {

// Goes on emitting in `block`, which stands after everything emitted so far, as
// clang's `EmitBlock` places a block where emission reaches it. A block is made
// before this, to be branched to, and where it was made says nothing of where
// it runs. A pass of the optimizer that goes over a function in the order its
// blocks stand, again while anything changed, settles in few sweeps one whose
// blocks stand in the order they run.
void EmitBlock(llvm::IRBuilderBase& builder, llvm::BasicBlock* block);

}  // namespace lyra::backend::llvm_backend

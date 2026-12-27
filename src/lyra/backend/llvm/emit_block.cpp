#include "lyra/backend/llvm/emit_block.hpp"

#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>

namespace lyra::backend::llvm_backend {

void EmitBlock(llvm::IRBuilderBase& builder, llvm::BasicBlock* block) {
  block->moveAfter(&block->getParent()->back());
  builder.SetInsertPoint(block);
}

}  // namespace lyra::backend::llvm_backend

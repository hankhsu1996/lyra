#pragma once

#include <vector>

#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::mir_transform {

// A node and the block naming it, as a pass follows operands across the
// blocks a body's statements hold.
struct NodeRef {
  const mir::Block* block = nullptr;
  mir::ExprId id;

  [[nodiscard]] auto Get() const -> const mir::Expr& {
    return block->exprs.Get(id);
  }
  // Another node of the same block.
  [[nodiscard]] auto At(mir::ExprId other) const -> NodeRef {
    return {.block = block, .id = other};
  }

  auto operator==(const NodeRef&) const -> bool = default;
};

// The node a chain of block expressions starting at a node ends with, which
// runs after their steps, and the blocks of those steps, outermost first.
struct Chain {
  NodeRef value;
  std::vector<const mir::Block*> steps;
};

[[nodiscard]] auto ChainOf(NodeRef node) -> Chain;

}  // namespace lyra::mir_transform

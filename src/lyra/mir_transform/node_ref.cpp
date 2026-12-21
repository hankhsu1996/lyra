#include "lyra/mir_transform/node_ref.hpp"

#include <variant>

#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::mir_transform {

auto ChainOf(NodeRef node) -> Chain {
  Chain chain{.value = node, .steps = {}};
  while (const auto* block =
             std::get_if<mir::BlockExpr>(&chain.value.Get().data)) {
    const mir::Block& steps = chain.value.block->child_scopes.Get(block->scope);
    chain.steps.push_back(&steps);
    chain.value = NodeRef{.block = &steps, .id = block->value};
  }
  return chain;
}

}  // namespace lyra::mir_transform

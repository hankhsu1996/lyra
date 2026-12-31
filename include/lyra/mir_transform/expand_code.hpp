#pragma once

#include <functional>
#include <map>
#include <optional>

#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir_transform/node_ref.hpp"

// Stating again, in a block a rewrite builds, a value the code it replaces
// computes, as LLVM's `SCEVExpander` states a loop's value ahead of the loop.
namespace lyra::mir_transform {

// What each local the replaced code declares is initialized with.
using LocalInits = std::map<mir::LocalId, NodeRef>;

// What initializes the local of `inits` that the read `node` reads, where it
// reads one.
[[nodiscard]] auto InitReadBy(NodeRef node, const LocalInits& inits)
    -> std::optional<NodeRef>;

// Whether `node` and everything it takes can be stated again in another
// block, node for node, as `SCEVExpander::isSafeToExpand` asks: no block of
// steps, no choice among them, and no local of `inits` but through a read of
// the value it holds.
[[nodiscard]] auto IsSafeToExpand(NodeRef node, const LocalInits& inits)
    -> bool;

// `node` stated again in the block `into` builds, node for node, a read of a
// local of `inits` stated as what initializes it, as
// `SCEVExpander::expandCodeFor` does.
using Into = std::function<mir::ExprId(mir::Expr)>;
auto ExpandCode(NodeRef node, const Into& into, const LocalInits& inits)
    -> mir::ExprId;

}  // namespace lyra::mir_transform

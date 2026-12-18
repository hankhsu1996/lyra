#pragma once

#include "lyra/base/id.hpp"

namespace lyra::mir {

// A block's position in its enclosing block's child-scope arena. It sits in a
// header of its own because both a statement and an expression can name a
// block, and the two live in headers that cannot include each other.
using BlockId = base::Id<struct BlockIdTag>;

}  // namespace lyra::mir

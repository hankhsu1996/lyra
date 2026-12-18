#pragma once

#include "lyra/base/id.hpp"

namespace lyra::mir {

// Where a scope the run builds nothing for stands among those the scope of the
// hierarchy declaring it lists (LRM 37.12), which the scopes inside it and the
// data objects lying in it name it by. Meaningless alone, since ordinal 0 of
// one scope is unrelated to ordinal 0 of another.
using LexicalScopeOrdinal = base::Id<struct LexicalScopeOrdinalTag>;

}  // namespace lyra::mir

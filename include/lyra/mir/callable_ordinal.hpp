#pragma once

#include "lyra/base/id.hpp"

namespace lyra::mir {

// Where a callable stands among the callables its owner declares -- a class's,
// or the unit's namespace's -- counted in the order the owner declares them, as
// rustc's disambiguator tells apart the definitions one parent holds.
// Meaningless alone, since ordinal 0 of one owner is unrelated to ordinal 0 of
// another; it is what spells a body nothing names, which only its owner's own
// code reaches.
using CallableOrdinal = base::Id<struct CallableOrdinalTag>;

}  // namespace lyra::mir

#pragma once

#include "lyra/base/id.hpp"

namespace lyra::mir {

// Where one block body stands among the block bodies of the unit body it was
// compiled in (LRM 27): what whoever assembles the program names the entry
// making a block of that body by, beside the unit and the body.
using BlockBodyOrdinal = base::Id<struct BlockBodyOrdinalTag>;

}  // namespace lyra::mir

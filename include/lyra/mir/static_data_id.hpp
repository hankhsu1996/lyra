#pragma once

#include "lyra/base/id.hpp"

namespace lyra::mir {

// Identity of a static datum one body's code names or the body defines: which
// of the body's data it is, counted in the order the body's lowering first
// asked for each, so text that only moves leaves it alone.
using StaticDataId = base::Id<struct StaticDataIdTag>;

}  // namespace lyra::mir

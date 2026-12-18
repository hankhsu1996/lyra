#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

// The class a scope of the design hierarchy is, under the identity the context
// holding it gives it: a unit's scope class registry, or a signature's list.
using ScopeClassId = base::Id<struct ScopeClassIdTag>;

}  // namespace lyra::hir

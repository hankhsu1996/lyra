#pragma once

#include "lyra/base/id.hpp"

namespace lyra::mir {

// Identity of a class static property (LRM 8.9) -- a named, mutable
// type-associated storage cell the class owns, shared by every instance.
// Scoped to the class that declares it; the type-associated counterpart of an
// instance member's `FieldId`.
using StaticPropertyId = base::Id<struct StaticPropertyIdTag>;

}  // namespace lyra::mir

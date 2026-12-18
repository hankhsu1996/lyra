#pragma once

#include "lyra/base/id.hpp"

namespace lyra::mir {

// Identity of a callable in its unit: its entry in the unit's one table of
// callable declarations, whoever declares it -- a class, its construction, the
// unit's namespace, a closure or a record. Meaningless beside another unit's.
using CallableId = base::Id<struct CallableIdTag>;

}  // namespace lyra::mir

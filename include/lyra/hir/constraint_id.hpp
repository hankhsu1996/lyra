#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

// Identity of one constraint (LRM 18.5) in the arena of the body that wrote it.
struct ConstraintIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ConstraintId = base::Id<ConstraintIdTag>;

}  // namespace lyra::hir

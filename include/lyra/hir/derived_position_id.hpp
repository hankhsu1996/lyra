#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

// A number of a part a scope's code names that differs between the objects
// built from the scope, which the scope derives from what each is constructed
// with: its place among those the scope derives.
struct DerivedPositionIdTag {
  static constexpr bool kStableWithinBody = true;
};
using DerivedPositionId = base::Id<DerivedPositionIdTag>;

}  // namespace lyra::hir

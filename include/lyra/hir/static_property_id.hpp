#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

// The declaration-order position of a class's static property (LRM 8.9)
// within its owning class's static-property arena. A static property is a
// type-associated storage cell, separate from an instance field; its arena is
// distinct from `ClassDecl.fields`, and a `StaticPropertyId` never crosses
// from one to the other.
struct StaticPropertyIdTag {
  static constexpr bool kStableWithinBody = true;
};
using StaticPropertyId = base::Id<StaticPropertyIdTag>;

}  // namespace lyra::hir

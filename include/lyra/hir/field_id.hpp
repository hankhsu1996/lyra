#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

// The declaration-order position of a class or aggregate field within its
// owning declaration's field arena. Two `FieldId` values compare on the raw
// position; the arena that mints them decides which declaration the id
// belongs to, so an id from one arena is never a valid handle in another.
struct FieldIdTag {
  static constexpr bool kStableWithinBody = true;
};
using FieldId = base::Id<FieldIdTag>;

}  // namespace lyra::hir

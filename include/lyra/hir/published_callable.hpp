#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

// Where a published callable sits in the list its unit published. A callable is
// reached by the symbol its declaring unit emits it under rather than by a
// position in an object, so this orders the publication and nothing else.
struct PublishedCallableIdTag {
  static constexpr bool kStableWithinBody = true;
};
using PublishedCallableId = base::Id<PublishedCallableIdTag>;

}  // namespace lyra::hir

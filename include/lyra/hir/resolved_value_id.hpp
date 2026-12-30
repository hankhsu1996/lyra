#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

// A value the specialization its reader's code runs as settles (LRM 8.25), by
// its position among those that code reads.
struct ResolvedValueIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ResolvedValueId = base::Id<ResolvedValueIdTag>;

}  // namespace lyra::hir

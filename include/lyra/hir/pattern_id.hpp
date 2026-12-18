#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

struct PatternIdTag {
  static constexpr bool kStableWithinBody = true;
};
using PatternId = base::Id<PatternIdTag>;

}  // namespace lyra::hir

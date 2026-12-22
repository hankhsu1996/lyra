#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

struct ProceduralVarIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ProceduralVarId = base::Id<ProceduralVarIdTag>;

}  // namespace lyra::hir

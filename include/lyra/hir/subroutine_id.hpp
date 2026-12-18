#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

struct StructuralSubroutineIdTag {
  static constexpr bool kStableWithinBody = true;
};
using StructuralSubroutineId = base::Id<StructuralSubroutineIdTag>;

}  // namespace lyra::hir

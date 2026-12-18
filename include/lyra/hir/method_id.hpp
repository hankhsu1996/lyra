#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

struct MethodIdTag {
  static constexpr bool kStableWithinBody = true;
};
using MethodId = base::Id<MethodIdTag>;

}  // namespace lyra::hir

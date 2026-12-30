#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

// The position of one instance among those a run-time class is applied to
// (LRM 6.22, 8.25), the instance declaring the class first where one does.
struct InstancePositionTag {
  static constexpr bool kStableWithinBody = true;
};
using InstancePosition = base::Id<InstancePositionTag>;

inline constexpr InstancePosition kDeclaringInstancePosition{0};

}  // namespace lyra::hir

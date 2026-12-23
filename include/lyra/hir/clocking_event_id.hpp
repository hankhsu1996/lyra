#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

// A clocking event that assertions and sampled value functions name, by its
// position among the distinct ones a scope and the code replicated with it
// name.
struct ClockingEventIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ClockingEventId = base::Id<ClockingEventIdTag>;

}  // namespace lyra::hir

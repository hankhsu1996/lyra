#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

// A clocking block a structural scope declares (LRM 14.3), by its position
// among that scope's blocks.
struct ClockingBlockIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ClockingBlockId = base::Id<ClockingBlockIdTag>;

// A clockvar of a clocking block (LRM 14.3), by its position among the
// block's.
struct ClockvarIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ClockvarId = base::Id<ClockvarIdTag>;

// What lands the drives of one output of a clocking block (LRM 14.16), named by
// the block and the output: a callable the scope declaring the block publishes
// and defines, though the source wrote none, since the output's skew is that
// instance's (LRM 14.4). It stands beside the ids because both the drive's
// control and the publication name it.
struct ClockingOutputLanding {
  ClockingBlockId block;
  ClockvarId clockvar;

  auto operator==(const ClockingOutputLanding&) const -> bool = default;
};

}  // namespace lyra::hir

#pragma once

#include <compare>
#include <cstdint>

#include "lyra/base/pool_id.hpp"

namespace lyra::mir {

// Identity of a static datum one body's code names and another artifact
// defines: which of the body's data it is, counted in the order the body's
// lowering first asked for each, so text that only moves leaves it alone.
struct StaticDataId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const StaticDataId&) const -> std::strong_ordering = default;
};

}  // namespace lyra::mir

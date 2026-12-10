#pragma once

#include <compare>
#include <cstdint>

#include "lyra/base/pool_id.hpp"

namespace lyra::hir {

// The value one read in a scope's code takes from those each object of the
// scope is constructed with, settled by the front end as it elaborated the
// object: its position among them. Each read has a position of its own, in the
// order the code states the reads, so equal code numbers them alike.
struct ElaborationConstantId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const ElaborationConstantId&) const
      -> std::strong_ordering = default;
};

}  // namespace lyra::hir

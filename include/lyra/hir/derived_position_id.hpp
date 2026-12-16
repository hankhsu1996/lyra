#pragma once

#include <compare>
#include <cstdint>

#include "lyra/base/pool_id.hpp"

namespace lyra::hir {

// A number of a part a scope's code names that differs between the objects
// built from the scope, which the scope derives from what each is constructed
// with: its place among those the scope derives.
struct DerivedPositionId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const DerivedPositionId&) const
      -> std::strong_ordering = default;
};

}  // namespace lyra::hir

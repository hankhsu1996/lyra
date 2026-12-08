#pragma once

#include <compare>
#include <cstdint>

#include "lyra/base/pool_id.hpp"

namespace lyra::hir {

// Identity of a DPI-C import (LRM 35.4) among its compilation unit's foreign
// imports. A bodyless external callable, distinct from a body-bearing
// structural subroutine.
struct ForeignImportId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const ForeignImportId&) const
      -> std::strong_ordering = default;
};

}  // namespace lyra::hir

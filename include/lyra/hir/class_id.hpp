#pragma once

#include <compare>
#include <cstddef>
#include <cstdint>
#include <functional>

#include "lyra/base/pool_id.hpp"

namespace lyra::hir {

struct ClassId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const ClassId&) const -> std::strong_ordering = default;
};

}  // namespace lyra::hir

template <>
struct std::hash<lyra::hir::ClassId> {
  auto operator()(lyra::hir::ClassId id) const noexcept -> std::size_t {
    return std::hash<std::uint32_t>{}(id.value);
  }
};

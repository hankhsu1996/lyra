#pragma once

#include <compare>
#include <cstdint>

#include "lyra/base/pool_id.hpp"

namespace lyra::mir {

// Where a scope the run builds nothing for stands among those the scope of the
// hierarchy declaring it lists (LRM 37.12), which the scopes inside it and the
// data objects lying in it name it by. Meaningless alone, since ordinal 0 of
// one scope is unrelated to ordinal 0 of another.
struct LexicalScopeOrdinal {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const LexicalScopeOrdinal&) const
      -> std::strong_ordering = default;
};

}  // namespace lyra::mir

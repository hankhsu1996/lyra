#pragma once

#include <compare>
#include <cstdint>

#include "lyra/base/pool_id.hpp"

namespace lyra::hir {

// Which LRM 7.12 array-method `with` clause, among the clauses whose bodies
// enclose it, a clause is: how many of them there are. A reference to the
// clause's element or index can name only the clause it stands in or one
// enclosing it, so this tells apart each it can name, and names it the same
// however deeply the reference is nested further. It counts only the clauses
// around it, so equal text yields equal clauses wherever it stands.
struct WithClauseDepth {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const WithClauseDepth&) const
      -> std::strong_ordering = default;
};

// The two values an LRM 7.12 array-method `with` clause provides per iteration:
// the element (`item`) and its index / key (`item.index`).
enum class IterationBindingRole : std::uint8_t { kElement, kIndex };

}  // namespace lyra::hir

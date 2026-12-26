#pragma once

#include <algorithm>
#include <cstddef>
#include <vector>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/value_set.hpp"

namespace lyra::runtime {

// Values nothing holds, what each may be, and the relations that must hold
// among them: a component of a counting problem (Bayardo and Pehoushek, AAAI
// 2000).
struct Component {
  // In increasing order.
  std::vector<LeafId> leaves;
  // By the places of `leaves`.
  std::vector<ValueSet> domains;
  // One bit each, over `leaves` alone, all of which must be true.
  std::vector<TermId> relations;

  [[nodiscard]] auto PlaceOf(LeafId leaf) const -> std::size_t {
    return static_cast<std::size_t>(
        std::ranges::lower_bound(leaves, leaf) - leaves.begin());
  }
  [[nodiscard]] auto DomainOf(LeafId leaf) const -> const ValueSet& {
    return domains[PlaceOf(leaf)];
  }
};

}  // namespace lyra::runtime

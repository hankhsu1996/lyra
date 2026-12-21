#pragma once

#include <cstdint>
#include <vector>

namespace lyra::mir {

// How a value of a type numbers its positions, as a takeover of a variable
// counts them (LRM 10.6.2): how many it has, and, for a product, the position
// each component's first lies at, the first component's at 0 -- as clang's
// record layout keeps each field's offset and rustc's layout each field's
// offset, so where a component starts is looked up rather than added up from
// the components before it. Every other type has no components here.
struct PositionLayout {
  std::uint64_t count;
  std::vector<std::uint64_t> component_offsets;
};

}  // namespace lyra::mir

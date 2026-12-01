#include "lyra/value/fixed_array_value.hpp"

#include <cstddef>
#include <span>

#include "lyra/base/simulation_error.hpp"
#include "lyra/value/any_value.hpp"
#include "lyra/value/fixed_array_type.hpp"
#include "lyra/value/laid_out_value.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::value {

auto ArrayHolding(
    const FixedArrayType& type, std::span<const void* const> items)
    -> LaidOutValue {
  return BuiltArray(type, [&](std::size_t i, void* out) {
    type.ElementType().Type().Copy(items[i], out);
  });
}

auto ArrayFromElements(
    const FixedArrayType& type, std::span<const void* const> items)
    -> LaidOutValue {
  if (items.size() != type.Count()) {
    // LRM 7.6.
    throw SimulationError(
        "a fixed-size unpacked array of {} elements cannot be assigned an "
        "array of {}",
        type.Count(), items.size());
  }
  return ArrayHolding(type, items);
}

}  // namespace lyra::value

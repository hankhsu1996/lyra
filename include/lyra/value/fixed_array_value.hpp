#pragma once

#include <span>

#include "lyra/value/any_value.hpp"
#include "lyra/value/fixed_array_type.hpp"
#include "lyra/value/laid_out_value.hpp"

namespace lyra::value {

// An array of `type` whose element at each position `build(position,
// element_out)` builds.
template <typename Build>
[[nodiscard]] auto BuiltArray(const FixedArrayType& type, Build build)
    -> LaidOutValue {
  return LaidOutValue(AnyValue::Built(type.Type(), [&](void* out) {
    type.BuildEach(out, build);
  }));
}

// An array of `type` holding copies of what `items` names, in order, which are
// as many as it has elements.
[[nodiscard]] auto ArrayHolding(
    const FixedArrayType& type, std::span<const void* const> items)
    -> LaidOutValue;

// LRM 7.6: an array of `type` holding copies of what `items` names, in order.
// How many elements a fixed-size array has is a declared property of the
// variable being written, so a source of another size is a run-time error and
// the assignment does not happen.
[[nodiscard]] auto ArrayFromElements(
    const FixedArrayType& type, std::span<const void* const> items)
    -> LaidOutValue;

}  // namespace lyra::value

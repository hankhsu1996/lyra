#include "lyra/value/dynamic_array_type.hpp"

#include <bit>
#include <cstddef>
#include <cstdint>

#include "lyra/base/internal_error.hpp"
#include "lyra/value/container_core.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::value {

namespace {

auto CoreOf(const void* array) -> const DynamicArrayCore& {
  return *static_cast<const DynamicArrayCore*>(array);
}

}  // namespace

auto DynamicArrayType::Count(const void* array) -> std::size_t {
  return CoreOf(array).count;
}

auto DynamicArrayType::GetUnchecked(const void* array, std::size_t index)
    -> const void* {
  const DynamicArrayCore& core = CoreOf(array);
  if (index >= core.count) {
    throw InternalError(
        "the element of a dynamic array is asked at an index past its last "
        "-- please report this as a bug");
  }
  return DynamicArrayPlace(core, core.data, index);
}

auto DynamicArrayType::GetUnchecked(void* array, std::size_t index) -> void* {
  const DynamicArrayCore& core = CoreOf(array);
  if (index >= core.count) {
    throw InternalError(
        "the element of a dynamic array is asked at an index past its last "
        "-- please report this as a bug");
  }
  return DynamicArrayPlace(core, core.data, index);
}

namespace {

// The element a path's step names in the dynamic array at `array`, read or
// written as `Bytes` is; none past the last. Only a dynamic array type's table
// names this, so the type it is handed opens that record.
template <class Part, class Bytes>
auto ElementAtStep(const ValueType& type, Bytes* array, std::uint32_t step)
    -> Part {
  if (step >= DynamicArrayType::Count(array)) {
    return {.at = nullptr, .type = nullptr};
  }
  return {
      .at = DynamicArrayType::GetUnchecked(array, step),
      .type =
          &std::bit_cast<const DynamicArrayType*>(&type)->ElementType().Type()};
}

}  // namespace

extern "C" {
constinit const StepWitnessTable lyra_rt_dynamic_array_step_witness_table{
    .part = &ElementAtStep<ValuePart, const void>,
    .part_mut = &ElementAtStep<ValuePartMut, void>};
}

}  // namespace lyra::value

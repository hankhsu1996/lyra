#include "lyra/value/tuple_type.hpp"

#include <bit>
#include <cstddef>
#include <cstdint>
#include <span>

#include "lyra/base/internal_error.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::value {

namespace {

// The component `index` a tuple of `type` lists.
auto Stated(const TupleType& type, std::size_t index) -> const TupleComponent& {
  const std::span<const TupleComponent> stated = type.Components();
  if (index >= stated.size()) {
    throw InternalError("TupleType: a component index is out of range");
  }
  return stated[index];
}

// The component a path's step names in the tuple at `tuple`, read or written
// as `Bytes` is; none past the last. A tuple type opens with the numbers every
// type states, so the type handed is the tuple type's own address.
template <class Part, class Bytes>
auto ComponentAtStep(const ValueType& type, Bytes* tuple, std::uint32_t step)
    -> Part {
  const auto& tuple_type = *std::bit_cast<const TupleType*>(&type);
  if (step >= tuple_type.Components().size()) {
    return {.at = nullptr, .type = nullptr};
  }
  return {
      .at = tuple_type.ComponentAt(tuple, step),
      .type = tuple_type.Components()[step].type};
}

}  // namespace

auto TupleType::ComponentAt(void* laid_out, std::size_t index) const -> void* {
  return Offset(laid_out, Stated(*this, index).offset);
}

auto TupleType::ComponentAt(const void* laid_out, std::size_t index) const
    -> const void* {
  return Offset(laid_out, Stated(*this, index).offset);
}

extern "C" {
constinit const StepWitnessTable lyra_rt_tuple_step_witness_table{
    .part = &ComponentAtStep<ValuePart, const void>,
    .part_mut = &ComponentAtStep<ValuePartMut, void>};
}

}  // namespace lyra::value

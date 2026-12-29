#include "lyra/value/fixed_array_type.hpp"

#include <bit>
#include <cstddef>
#include <cstdint>
#include <optional>

#include "lyra/base/internal_error.hpp"
#include "lyra/value/element_type.hpp"
#include "lyra/value/formation.hpp"
#include "lyra/value/layout.hpp"
#include "lyra/value/position.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/value_type_kind.hpp"

namespace lyra::value {

namespace {

auto LayoutOf(const ValueType& element, std::size_t count) -> SequenceLayout {
  return SequenceLayoutOf(element.Layout(), count);
}

}  // namespace

FixedArrayType::FixedArrayType(
    const ValueWitnessTable& witnesses, const value::ElementType& element,
    std::uint32_t count)
    : FixedArrayType(
          witnesses, element, count, LayoutOf(element.Type(), count)) {
}

FixedArrayType::FixedArrayType(
    const ValueWitnessTable& witnesses, const value::ElementType& element,
    std::uint32_t count, SequenceLayout layout)
    : type_(
          witnesses, static_cast<std::uint32_t>(layout.whole.size),
          static_cast<std::uint32_t>(layout.whole.align),
          ValueTypeKind::kFixedArray),
      count_(count),
      element_(&element) {
}

auto FixedArrayType::Stride() const -> std::size_t {
  return LayoutOf(element_->Type(), count_).stride;
}

auto FixedArrayType::GetUnchecked(const void* array, std::size_t index) const
    -> const void* {
  if (index >= count_) {
    throw InternalError(
        "the element of a fixed-size array is asked at an index past its "
        "last -- please report this as a bug");
  }
  return Offset(array, index * Stride());
}

auto FixedArrayType::GetUnchecked(void* array, std::size_t index) const
    -> void* {
  if (index >= count_) {
    throw InternalError(
        "the element of a fixed-size array is asked at an index past its "
        "last -- please report this as a bug");
  }
  return Offset(array, index * Stride());
}

auto FixedArrayType::ElementMut(
    void* array, std::optional<std::int64_t> position, Formation& formed) const
    -> void* {
  const std::optional<std::size_t> ordinal = ElementOrdinal(position, count_);
  formed = ordinal ? Formation::kExisting : Formation::kNowhere;
  return ordinal ? GetUnchecked(array, *ordinal) : element_->DiscardedWrite();
}

FixedArrayType::Building::Building(const FixedArrayType& type, void* out)
    : type_(&type), out_(out) {
}

FixedArrayType::Building::~Building() {
  if (finished_) {
    return;
  }
  for (std::size_t i = 0; i < built_; ++i) {
    type_->ElementType().Type().Destroy(Offset(out_, i * type_->Stride()));
  }
}

auto FixedArrayType::Building::Next() -> void* {
  return Offset(out_, built_ * type_->Stride());
}

void FixedArrayType::Building::Advance() {
  ++built_;
}

void FixedArrayType::Building::Finish() {
  finished_ = true;
}

namespace {

// The element a path's step names in the fixed-size array at `array`, read or
// written as `Bytes` is; none past the last. Only a fixed-size array type's
// table names this, so the type it is handed opens that record.
template <class Part, class Bytes>
auto ElementAtStep(const ValueType& type, Bytes* array, std::uint32_t step)
    -> Part {
  const auto& array_type = *std::bit_cast<const FixedArrayType*>(&type);
  if (step >= array_type.Count()) {
    return {.at = nullptr, .type = nullptr};
  }
  return {
      .at = array_type.GetUnchecked(array, step),
      .type = &array_type.ElementType().Type()};
}

// Whether the fixed-size array at `array`, assigned another, then equals it,
// which it answers as its first element does: every element is declared as that
// one is, and there is always one (LRM 7.4.2).
auto AdmitsEveryValue(const ValueType& type, const void* array) -> bool {
  const auto& array_type = *std::bit_cast<const FixedArrayType*>(&type);
  return array_type.ElementType().Type().AdmitsEveryValue(
      array_type.GetUnchecked(array, 0));
}

}  // namespace

extern "C" {
constinit const StepWitnessTable lyra_rt_fixed_array_step_witness_table{
    .part = &ElementAtStep<ValuePart, const void>,
    .part_mut = &ElementAtStep<ValuePartMut, void>};
constinit const AssignmentWitnessTable
    lyra_rt_fixed_array_assignment_witness_table{
        .admits_every_value = &AdmitsEveryValue};
}

}  // namespace lyra::value

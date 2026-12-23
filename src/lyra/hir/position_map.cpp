#include "lyra/hir/position_map.hpp"

#include <cstdint>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/packed_layout.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/range_bounds.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/support/range_direction.hpp"

namespace lyra::hir {

namespace {

constexpr PositionMap kIdentity{
    .origin = 0, .reversed = false, .step = 1, .from_right = false};

}  // namespace

auto PositionMapOf(const CompilationUnit& unit, TypeId receiver)
    -> PositionMap {
  // One vector numbered `[width-1:0]` (LRM 7.2.1, 7.3.1), a bit per step.
  constexpr PositionMap kBitsFromZero{
      .origin = 0, .reversed = false, .step = 1, .from_right = true};
  const auto numbers_no_parts = []() -> PositionMap {
    throw InternalError(
        "PositionMapOf: a select reaching by position has a receiver that "
        "numbers its parts, and this one does not");
  };
  return unit.types.Get(receiver).Visit(
      Overloaded{
          [&](const PackedArrayType& packed) {
            const std::uint64_t element_width =
                BitWidthOf(unit, unit.types.Get(packed.element_type));
            return PositionMap{
                .origin = packed.dim.right,
                .reversed = !support::IsDescending(packed.dim.Direction()),
                .step = static_cast<std::int64_t>(element_width),
                .from_right = true};
          },
          // An enumeration is numbered the way its base is (LRM 6.19).
          [&](const EnumType& enumeration) {
            return PositionMapOf(
                unit, unit.DefinitionOf(enumeration).base_type);
          },
          [&](const ScalarBitType&) { return kBitsFromZero; },
          [&](const PackedStructType&) { return kBitsFromZero; },
          [&](const PackedUnionType&) { return kBitsFromZero; },
          // Element order runs left to right (LRM 7.6), so a descending range
          // counts down from its left bound.
          [&](const UnpackedArrayType& array) {
            return PositionMap{
                .origin = array.dim.left,
                .reversed = support::IsDescending(array.dim.Direction()),
                .step = 1,
                .from_right = false};
          },
          [&](const DynamicArrayType&) { return kIdentity; },
          [&](const QueueType&) { return kIdentity; },
          [&](const StringType&) { return kIdentity; },
          [&](const UnpackedStructType&) { return numbers_no_parts(); },
          [&](const UnpackedUnionType&) { return numbers_no_parts(); },
          [&](const AssociativeArrayType&) { return numbers_no_parts(); },
          [&](const WildcardIndexType&) { return numbers_no_parts(); },
          [&](const EventType&) { return numbers_no_parts(); },
          [&](const RealType&) { return numbers_no_parts(); },
          [&](const ShortRealType&) { return numbers_no_parts(); },
          [&](const RealTimeType&) { return numbers_no_parts(); },
          [&](const ChandleType&) { return numbers_no_parts(); },
          [&](const ClassHandleType&) { return numbers_no_parts(); },
          [&](const ImportedClassHandleType&) { return numbers_no_parts(); },
          [&](const WeakHandleType&) { return numbers_no_parts(); },
          [&](const CovergroupHandleType&) { return numbers_no_parts(); },
          [&](const UnitObjectType&) { return numbers_no_parts(); },
          [&](const UnitObjectsType&) { return numbers_no_parts(); },
          [&](const VirtualInterfaceType&) { return numbers_no_parts(); },
          [&](const NullType&) { return numbers_no_parts(); },
          [&](const DynamicType&) { return numbers_no_parts(); },
          [&](const VoidType&) { return numbers_no_parts(); },
      });
}

auto SliceCountOf(const CompilationUnit& unit, TypeId slice) -> std::uint64_t {
  const Type& type = unit.types.Get(slice);
  if (type.IsIntegral()) {
    return BitWidthOf(unit, type);
  }
  if (const auto* array = type.As<UnpackedArrayType>()) {
    return array->dim.ElementCount();
  }
  throw InternalError(
      "SliceCountOf: a slice is a packed value or a fixed-size array, and this "
      "one is neither -- please report this as a bug");
}

auto SliceStartOf(
    const RangeBounds& bounds, const PositionMap& map, std::uint64_t count)
    -> SliceStart<ExprId> {
  return std::visit(
      Overloaded{
          [&](const RangeConstantBounds& c) {
            return ConstantRangeStart(map, c.left_bound, c.right_bound);
          },
          [&](const RangeIndexedUpBounds& c) {
            return IndexedRangeStart(map, count, c.base_index, true);
          },
          [&](const RangeIndexedDownBounds& c) {
            return IndexedRangeStart(map, count, c.base_index, false);
          },
      },
      bounds);
}

auto SliceStartOf(
    const PublishedRange& range, const PositionMap& map, std::uint64_t count)
    -> SliceStart<std::int32_t> {
  return std::visit(
      Overloaded{
          [&](const PublishedConstantRange& c) {
            return ConstantRangeStart(map, c.left, c.right);
          },
          [&](const PublishedIndexedUpRange& c) {
            return IndexedRangeStart(map, count, c.base, true);
          },
          [&](const PublishedIndexedDownRange& c) {
            return IndexedRangeStart(map, count, c.base, false);
          },
      },
      range);
}

}  // namespace lyra::hir

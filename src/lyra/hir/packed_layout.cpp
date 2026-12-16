#include "lyra/hir/packed_layout.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/type.hpp"

namespace lyra::hir {

namespace {

// LRM 7.3.2: the tag names one of the members, so it is as wide as it takes to
// code every member name. One member needs no tag at all, which is why an
// untagged union and a single-member tagged union share a zero-width tag.
auto TagBitsFor(bool tagged, std::size_t member_count) -> std::uint32_t {
  if (!tagged || member_count == 0) return 0;
  return static_cast<std::uint32_t>(std::bit_width(member_count - 1));
}

}  // namespace

auto PackedLayoutOf(const CompilationUnit& unit, const Type& aggregate)
    -> PackedLayout {
  const auto* packed_struct = aggregate.As<PackedStructType>();
  const auto* packed_union = aggregate.As<PackedUnionType>();
  if (packed_struct == nullptr && packed_union == nullptr) {
    throw InternalError(
        "hir::PackedLayoutOf: type is not a packed struct or union");
  }
  const std::vector<PackedAggregateField>& fields =
      packed_struct != nullptr ? packed_struct->fields : packed_union->fields;

  PackedLayout layout;
  layout.members.reserve(fields.size());
  for (const PackedAggregateField& field : fields) {
    layout.members.push_back(
        PackedMemberLayout{
            .type = field.type,
            .bit_offset = 0,
            .bit_width = BitWidthOf(unit, unit.types.Get(field.type))});
  }

  if (packed_struct != nullptr) {
    // LRM 7.2.1: "The first member specified is the most significant", so a
    // member starts above everything declared after it.
    for (const PackedMemberLayout& member : layout.members) {
      layout.bit_width += member.bit_width;
    }
    std::uint64_t below = layout.bit_width;
    for (PackedMemberLayout& member : layout.members) {
      below -= member.bit_width;
      member.bit_offset = below;
    }
    return layout;
  }

  // LRM 7.3.1: members overlap at the least significant bits, so the vector
  // holds the widest of them -- preceded by the tag when there is one.
  layout.tag_bits = TagBitsFor(packed_union->tagged, layout.members.size());
  std::uint64_t widest = 0;
  for (const PackedMemberLayout& member : layout.members) {
    widest = std::max(widest, member.bit_width);
  }
  layout.bit_width = widest + layout.tag_bits;
  return layout;
}

auto BitWidthOf(const CompilationUnit& unit, const Type& type)
    -> std::uint64_t {
  const auto not_integral = []() -> std::uint64_t {
    throw InternalError("hir::BitWidthOf: type is not integral");
  };
  return type.Visit(
      Overloaded{
          [](const ScalarBitType&) -> std::uint64_t { return 1; },
          [&](const PackedArrayType& t) -> std::uint64_t {
            return t.dim.ElementCount() *
                   BitWidthOf(unit, unit.types.Get(t.element_type));
          },
          [&](const PackedStructType&) -> std::uint64_t {
            return PackedLayoutOf(unit, type).bit_width;
          },
          [&](const PackedUnionType&) -> std::uint64_t {
            return PackedLayoutOf(unit, type).bit_width;
          },
          [&](const EnumType& t) -> std::uint64_t {
            return BitWidthOf(
                unit, unit.types.Get(unit.DefinitionOf(t).base_type));
          },
          [](const VoidType&) -> std::uint64_t { return 0; },
          [&](const UnpackedStructType&) { return not_integral(); },
          [&](const UnpackedUnionType&) { return not_integral(); },
          [&](const UnpackedArrayType&) { return not_integral(); },
          [&](const DynamicArrayType&) { return not_integral(); },
          [&](const QueueType&) { return not_integral(); },
          [&](const AssociativeArrayType&) { return not_integral(); },
          [&](const WildcardIndexType&) { return not_integral(); },
          [&](const StringType&) { return not_integral(); },
          [&](const EventType&) { return not_integral(); },
          [&](const RealType&) { return not_integral(); },
          [&](const ShortRealType&) { return not_integral(); },
          [&](const RealTimeType&) { return not_integral(); },
          [&](const ChandleType&) { return not_integral(); },
          [&](const ClassHandleType&) { return not_integral(); },
          [&](const ImportedClassHandleType&) { return not_integral(); },
          [&](const WeakHandleType&) { return not_integral(); },
          [&](const CovergroupHandleType&) { return not_integral(); },
          [&](const UnitObjectType&) { return not_integral(); },
          [&](const UnitObjectsType&) { return not_integral(); },
          [&](const VirtualInterfaceType&) { return not_integral(); },
          [&](const NullType&) { return not_integral(); },
          [&](const DynamicType&) { return not_integral(); },
      });
}

auto IsFourState(const CompilationUnit& unit, const Type& type) -> bool {
  const auto any_member = [&](const std::vector<PackedAggregateField>& fields) {
    return std::ranges::any_of(fields, [&](const PackedAggregateField& field) {
      return IsFourState(unit, unit.types.Get(field.type));
    });
  };
  const auto not_integral = []() -> bool {
    throw InternalError("hir::IsFourState: type is not integral");
  };
  return type.Visit(
      Overloaded{
          [](const ScalarBitType& t) { return t.atom == BitAtom::kLogic; },
          [&](const PackedArrayType& t) {
            return IsFourState(unit, unit.types.Get(t.element_type));
          },
          [&](const PackedStructType& t) { return any_member(t.fields); },
          [&](const PackedUnionType& t) { return any_member(t.fields); },
          [&](const EnumType& t) {
            return IsFourState(
                unit, unit.types.Get(unit.DefinitionOf(t).base_type));
          },
          [](const VoidType&) { return false; },
          [&](const UnpackedStructType&) { return not_integral(); },
          [&](const UnpackedUnionType&) { return not_integral(); },
          [&](const UnpackedArrayType&) { return not_integral(); },
          [&](const DynamicArrayType&) { return not_integral(); },
          [&](const QueueType&) { return not_integral(); },
          [&](const AssociativeArrayType&) { return not_integral(); },
          [&](const WildcardIndexType&) { return not_integral(); },
          [&](const StringType&) { return not_integral(); },
          [&](const EventType&) { return not_integral(); },
          [&](const RealType&) { return not_integral(); },
          [&](const ShortRealType&) { return not_integral(); },
          [&](const RealTimeType&) { return not_integral(); },
          [&](const ChandleType&) { return not_integral(); },
          [&](const ClassHandleType&) { return not_integral(); },
          [&](const ImportedClassHandleType&) { return not_integral(); },
          [&](const WeakHandleType&) { return not_integral(); },
          [&](const CovergroupHandleType&) { return not_integral(); },
          [&](const UnitObjectType&) { return not_integral(); },
          [&](const UnitObjectsType&) { return not_integral(); },
          [&](const VirtualInterfaceType&) { return not_integral(); },
          [&](const NullType&) { return not_integral(); },
          [&](const DynamicType&) { return not_integral(); },
      });
}

}  // namespace lyra::hir

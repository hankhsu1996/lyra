#pragma once

#include <cstdint>
#include <vector>

#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"

namespace lyra::hir {

// Where the bits of a packed value lie. The standard fixes them from the
// declaration alone -- a packed array is its elements end to end (LRM 7.4.1),
// a packed structure its members with the first declared most significant
// (LRM 7.2.1), a packed union its members overlapping at the least significant
// bits (LRM 7.3.1) -- so they are a question about the type, answered the same
// to every layer that asks, and never cached beside the declaration, where the
// two could disagree. These are positions a program can address (`s[15:8]`
// names a member), not a storage choice.

// Where one member lands in its aggregate's vector, counted from the least
// significant bit, which is also the vector's own declared coordinate, since a
// packed aggregate is numbered `[width-1:0]`.
struct PackedMemberLayout {
  TypeId type = {};
  std::uint64_t bit_offset = 0;
  std::uint64_t bit_width = 0;
};

// `tag_bits` is the width of the leading run a tagged union carries to name
// the member it holds (LRM 7.3.2). It is zero whenever nothing distinguishes
// the members -- a structure, an untagged union, or a tagged union declaring a
// single member -- so a member access is checked exactly when the tag is wide
// enough to name more than one thing.
struct PackedLayout {
  std::vector<PackedMemberLayout> members;
  std::uint64_t bit_width = 0;
  std::uint32_t tag_bits = 0;
};

[[nodiscard]] auto PackedLayoutOf(
    const CompilationUnit& unit, const Type& aggregate) -> PackedLayout;

// How many bits a value of an integral type holds (LRM 6.11.1). A `void`
// member, which only a tagged union may declare (LRM 7.3.2), holds none: the
// tag alone says the value is that member.
[[nodiscard]] auto BitWidthOf(const CompilationUnit& unit, const Type& type)
    -> std::uint64_t;

// Whether a bit of an integral type takes four values rather than two: a
// packed array as its element does, an aggregate as soon as one member does
// (LRM 7.2.1, 7.3.1), an enumeration as its base (LRM 6.19).
[[nodiscard]] auto IsFourState(const CompilationUnit& unit, const Type& type)
    -> bool;

}  // namespace lyra::hir

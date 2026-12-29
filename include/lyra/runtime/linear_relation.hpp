#pragma once

#include <cstdint>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"

namespace lyra::runtime {

// The integers a value may be, in increasing order: the numbers it may hold,
// each read as two's complement or as unsigned. What the relation does with the
// value says which, and where that is the same either way, it is the one whose
// integers lie closer together.
struct AsInteger {
  std::vector<IntegerRange> integers;
  bool is_signed = false;

  auto operator==(const AsInteger&) const -> bool = default;
};
// One where the value is one of `ones` and zero where it is one of `zeros`,
// which are together what it may be, neither of them empty.
struct AsMembership {
  ValueSet ones;
  ValueSet zeros;

  auto operator==(const AsMembership&) const -> bool = default;
};

// The numbers of `width` bits `integers` are, read either way.
[[nodiscard]] auto NumbersOf(
    std::span<const IntegerRange> integers, std::uint32_t width) -> ValueSet;

// What a value adds to a sum of integers, times how much.
struct Addend {
  LeafId leaf;
  std::uint32_t width = 0;
  Integer coefficient = 0;
  std::variant<AsInteger, AsMembership> adds;

  // The least and the greatest it adds.
  [[nodiscard]] auto Bounds() const -> IntegerRange;

  auto operator==(const Addend&) const -> bool = default;
};

// A relation over bit vectors that is, wherever each value is one it may be,
// what the exact sum of some integers must be: where the arithmetic it is
// written in wraps, the sum may be each number that wraps to one allowed.
struct LinearRelation {
  // In increasing order of the values, none times zero, the first times more
  // than zero and no number dividing how much each is times, so that relations
  // of one sum have the same.
  std::vector<Addend> addends;
  // What the sum may be, in increasing order, of what it can be.
  std::vector<IntegerRange> sums;
};

// The relation `relation` of `component` as a linear one, or none where it is
// not one or its numbers are too large to be sure.
[[nodiscard]] auto LinearRelationOf(
    const ConstraintTerms& terms, TermFacts& facts, const Component& component,
    TermId relation) -> std::optional<LinearRelation>;

// What the bounds of a linear relation's sum say.
struct BoundsOfSum {
  // Whether some and whether all of what the addends may be makes it hold, as
  // far as the bounds tell.
  bool possible = true;
  bool certain = false;
  // What is left of each value the bounds take something from.
  std::vector<std::pair<LeafId, ValueSet>> narrowed;
};
[[nodiscard]] auto BoundsOf(const LinearRelation& relation) -> BoundsOfSum;

}  // namespace lyra::runtime

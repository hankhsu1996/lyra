#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/value_set.hpp"

namespace lyra::runtime {

// Every integer from `low` up to `high`, both among them.
struct IntegerRange {
  std::int64_t low = 0;
  std::int64_t high = 0;
};

// What a sum must be for its relation to hold.
enum class SumMustBe : std::uint8_t {
  kZero,
  kNotZero,
  kNegative,
  kNotNegative,
};

// A value of a sum of integers, times how much, with the integers it may be, in
// increasing order: the numbers it may hold, each read as unsigned or as two's
// complement, whichever lies closer together.
struct Addend {
  LeafId leaf;
  std::uint32_t width = 0;
  std::int64_t coefficient = 0;
  std::vector<IntegerRange> values;
};

// A relation over bit vectors that is, wherever each value is one it may be,
// what the exact sum of some integers must be: nothing in it wraps, or
// everything that does wraps alike.
struct LinearRelation {
  // Each value once, in increasing order, none times zero.
  std::vector<Addend> addends;
  std::int64_t constant = 0;
  SumMustBe must_be = SumMustBe::kZero;
};

// The relation `relation` of `component` as a linear one, or none where it is
// not one or its numbers are too large to be sure.
[[nodiscard]] auto LinearRelationOf(
    const ConstraintTerms& terms, const Component& component, TermId relation)
    -> std::optional<LinearRelation>;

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

// How many ways each partial sum of a linear relation can be completed, one
// value added at a time (dynamic programming over a linear constraint; Trick,
// Annals of Operations Research, 2003). A sum whose outcome no completion
// changes is not kept, so what is kept follows how far apart the sums still in
// question lie, times how many values are added.
class PartialSums {
 public:
  // Those of `relation`'s addends that `asked` names, by their places among
  // them, are counted and drawn, and the others only have to complete them.
  // None where more than `most_words` words of counts would be kept.
  [[nodiscard]] static auto Of(
      const LinearRelation& relation, const std::vector<bool>& asked,
      std::size_t most_words) -> std::optional<PartialSums>;

  [[nodiscard]] auto Count() const -> Natural {
    return WaysOver(0, {.low = start_, .high = start_});
  }
  // Adds to `drawn` a number for each value asked for, all of them together
  // uniform among those that can be completed, of which there is one.
  void Draw(
      DrawRng& rng, std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const;

  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  // A value added, and the sums before it is.
  struct Step {
    Addend addend;
    bool asked = false;
  };
  // The sums reached before a step, or after the last: those from `first` to
  // `last` are in question, one below or above them completed by everything or
  // by nothing.
  struct Sums {
    std::int64_t first = 0;
    std::int64_t last = -1;
    // How many ways there are where nothing can go wrong any more.
    Natural all;
    bool below_holds = false;
    bool above_holds = false;
    // How many words each count takes.
    std::size_t words = 1;
    // For each sum in question the ways to complete it and every one as many
    // whole strides below it, a stride being what one more of the value added
    // before adds.
    std::vector<std::uint64_t> running;
  };

  // How far apart one more of the value added before step `at` puts two sums.
  [[nodiscard]] auto StrideAt(std::size_t at) const -> std::int64_t;
  // How many ways there are to complete, from before step `at`, each of the
  // sums from `sums.low` to `sums.high`, a stride apart.
  [[nodiscard]] auto WaysOver(std::size_t at, IntegerRange sums) const
      -> Natural;
  // Those of adding each integer of `values` at step `at` to `sum`.
  [[nodiscard]] auto WaysAdding(
      std::size_t at, std::int64_t sum, IntegerRange values) const -> Natural;

  std::int64_t start_ = 0;
  std::vector<Step> steps_;
  std::vector<Sums> sums_;
};

}  // namespace lyra::runtime

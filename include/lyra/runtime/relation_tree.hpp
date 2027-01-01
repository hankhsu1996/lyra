#pragma once

#include <cstddef>
#include <cstdint>
#include <deque>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/runtime/ways_by_number.hpp"
#include "lyra/runtime/ways_to_differ.hpp"

namespace lyra::runtime {

// The solutions of values tied by sums and by products of two of them, no way
// around leading back: a tree, each relation joining the values it reads, and
// all relations of one pair of values joining it once. Seen from one value or
// one relation everything past a value depends on that value alone, so how many
// ways there are past it for each number it may be is worked out from the far
// ends of the tree in (counting by variable elimination along a tree; Dechter,
// Artificial Intelligence 113, 1999), and a solution is drawn from the near end
// out.
//
// That some values all differ ties them too, and the tree is seen from there:
// what each leads to depends on its own number, so its numbers have those ways
// and the values are counted over the numbers. Where the relations put those
// values in a line, each no less than the last, differing is being more, and
// that is what they are taken to say.
class RelationTree {
 public:
  // Its steps point into what it holds, which a move leaves in place.
  RelationTree(RelationTree&&) = default;
  auto operator=(RelationTree&&) -> RelationTree& = default;
  RelationTree(const RelationTree&) = delete;
  auto operator=(const RelationTree&) -> RelationTree& = delete;
  ~RelationTree() = default;

  // The solutions of `component`, told apart by the values `asked` names by
  // their places; none where a relation is neither of a sum nor of a product of
  // two values alone, where two read a value as other integers, one as signed
  // and one not, where they make no tree, where from wherever one starts some
  // pair of values leads on to the one that counts more than once in a relation
  // of theirs, where a value not asked for lies between others or among some
  // that must all differ, where two such sets of values lie in no line, or
  // where `budget`, which is left less what it took, does not allow it.
  [[nodiscard]] static auto Of(
      const ConstraintTerms& terms, TermFacts& facts,
      const Component& component, const std::vector<bool>& asked,
      CountingBudget& budget) -> std::optional<RelationTree>;

  // A value of 64 bits and what it is times in a sum, zero where it stands in
  // none.
  struct Summand {
    LeafId leaf;
    ValueSet numbers;
    Integer coefficient = 0;
  };
  // The numbers of `values` that make the sum of them one of `sums`, of which
  // there is at least one; none where `budget` does not allow counting them.
  [[nodiscard]] static auto OfSum(
      std::span<const Summand> values, std::vector<IntegerRange> sums,
      CountingBudget& budget) -> std::optional<RelationTree>;

  // The solutions of `component`, every value of which is asked for, past one
  // that is drawn elsewhere, the one at the place `given`: its number comes
  // with each question, read as two's complement where `is_signed` says so.
  // None where the relations make no tree, where `budget` does not allow
  // counting it, and where they read that value the other way or some values
  // must all differ.
  [[nodiscard]] static auto PastValue(
      const ConstraintTerms& terms, TermFacts& facts,
      const Component& component, std::size_t given, bool is_signed,
      CountingBudget& budget) -> std::optional<RelationTree>;

  // How many solutions there are, where no value is given.
  [[nodiscard]] auto Count() const -> const Natural& {
    return count_;
  }
  // The numbers of the value given the others may have ways for, in increasing
  // order, over each range of which the same windows say how many.
  [[nodiscard]] auto GivenNumbers() const -> const std::vector<IntegerRange>& {
    return given_.numbers;
  }
  // How many ways the others have where the value given is `number`, one of
  // those, and no fewer than they have at any of `range`.
  [[nodiscard]] auto WaysPast(Integer number) const -> Natural;
  [[nodiscard]] auto MostWaysPast(IntegerRange range) const -> Natural;
  // Adds the numbers of the others to `drawn` where the value given is
  // `number`, each way they have as likely as any other. Answers how many words
  // of counts were gone through for it.
  auto DrawPast(
      Integer number, DrawRng& rng,
      std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const
      -> std::size_t;
  // Adds the number of each value asked for to `drawn`, each solution as likely
  // as any other, where there is one. Answers how many words of counts were
  // gone through for it, none where each number was found at once.
  auto Draw(DrawRng& rng, std::vector<std::pair<LeafId, std::uint64_t>>& drawn)
      const -> std::size_t;
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  class Builder;

  // A step still to take, and the number that decides it.
  using Decided = std::pair<std::size_t, Integer>;

  RelationTree() = default;

  // Draws every value but one given, taking the steps `open` and those of the
  // tree's own roots.
  auto DrawWith(
      std::vector<Decided> open, DrawRng& rng,
      std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const
      -> std::size_t;

  // How the number of a step's value is read off the number taken from its
  // windows: it is that number; it is how far on that lies, over what the value
  // is times; it is any of the numbers of the window it was taken from; or it
  // is one of those that have ways of their own, and leads to the number taken.
  struct NumberItself {};
  struct DifferenceOver {
    Integer coefficient = 0;
  };
  struct AnyOf {
    std::vector<ValueSet> numbers;
  };
  // What a step has while the number that decides it is one of `numbers`.
  struct WaysOver {
    IntegerRange numbers;
    WaysInWindows ways;
  };
  // One value taken out of what ties it to those before it, the number they
  // come to choosing the windows its own is taken from.
  struct Step {
    // In increasing order of the numbers, at any other of which it has none.
    std::vector<WaysOver> ways;
    LeafId leaf;
    std::uint32_t width = 0;
    std::variant<NumberItself, DifferenceOver, AnyOf, WaysOfSum> number;
    // The steps the number taken decides, whose ways are what it has.
    std::vector<std::size_t> next;
    // Of a value of a sum that has ways of its own, the steps those are of.
    std::vector<std::size_t> of_value;

    [[nodiscard]] auto WaysAt(Integer number) const -> const WaysInWindows*;
  };

  // Values that must all differ, drawn together and before all they lead to.
  struct Differing {
    struct Value {
      LeafId leaf;
      std::uint32_t width = 0;
      // How the steps read its number.
      bool is_signed = false;
      // The steps its number decides, whose ways are what that has.
      std::vector<std::size_t> next;
    };
    WaysToDiffer ways;
    std::vector<Value> values;
  };

  Natural count_{1};
  // What the steps take their numbers from, at places that stay.
  std::deque<WaysByNumber> functions_;
  std::vector<Step> steps_;
  // The first step of a tree, which the number zero decides, and what it has
  // there, which every draw asks.
  struct Root {
    std::size_t step = 0;
    Natural ways;
  };
  std::vector<Root> roots_;
  // The value whose number is asked for with each question, where there is one:
  // its numbers and the steps they decide.
  struct Given {
    std::vector<IntegerRange> numbers;
    std::vector<std::size_t> next;
  };
  Given given_;
  std::optional<Differing> differing_;
  // The values no relation ties to another.
  std::vector<std::pair<LeafId, ValueSet>> free_;
};

}  // namespace lyra::runtime

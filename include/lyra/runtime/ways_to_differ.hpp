#pragma once

#include <cstddef>
#include <cstdint>
#include <map>
#include <optional>
#include <span>
#include <vector>

#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/runtime/ways_by_number.hpp"

namespace lyra::runtime {

// The ways values that must all differ have together, each number of a value
// having some ways of its own. Values meet only in the numbers they take, so
// they are counted over the numbers and not over the values: numbers that leave
// every value the same ways are alike, wherever they lie, and what matters of
// them is how many are taken, by values of which kind. Values are of one kind
// where each number has the same ways for them. So it costs by the kinds, where
// going over the values would keep apart every set of numbers taken (as the
// elementary symmetric polynomials of a determinantal point process count its
// subsets; Kulesza and Taskar, 2012, 5.2).
class WaysToDiffer {
 public:
  // The numbers of a value by the ways each of them has, none of them zero.
  using NumbersByWays = std::map<Natural, ValueSet>;

  // The ways of `values`, of which there is one; nothing where `budget`, which
  // is left less what it took, does not allow it.
  [[nodiscard]] static auto Of(
      std::span<const NumbersByWays> values, CountingBudget& budget)
      -> std::optional<WaysToDiffer>;

  [[nodiscard]] auto Count() const -> const Natural& {
    return left_.front().back();
  }
  // A number for each value, all of them as likely as they have ways together,
  // of which there is one. Adds to `words` how many words of counts were gone
  // through.
  [[nodiscard]] auto Draw(DrawRng& rng, std::size_t& words) const
      -> std::vector<std::uint64_t>;
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  // Numbers that each have the same ways as any other of them, by the kinds of
  // value.
  struct AlikeNumbers {
    ValueSet numbers;
    // How many of them values can take.
    std::size_t most = 0;
    std::vector<Natural> ways;
  };
  // What taking some of the alike numbers takes: by kind and how many values of
  // it, their ways times each other; and by how many in all, the ways to give
  // each of so many values another of the numbers.
  struct Takings {
    std::vector<std::vector<Natural>> ways;
    std::vector<Natural> numbers;
  };

  WaysToDiffer() = default;

  void SortValues(std::span<const NumbersByWays> values);
  void SortNumbers(std::span<const NumbersByWays> values);
  // Lays out the states and how long a count may be, and answers whether
  // `budget` allows the counting. Where it does, what that takes is taken off
  // it.
  [[nodiscard]] auto LayOutWithin(
      std::span<const NumbersByWays> values, CountingBudget& budget) -> bool;
  // About how many words of counts are kept, exact only below `most`.
  [[nodiscard]] auto WordsKept(std::size_t most) const -> std::size_t;
  void CountLeft();

  // The ways to choose `some` of `of` values.
  [[nodiscard]] auto Choices(std::size_t of, std::size_t some) const
      -> const Natural&;
  [[nodiscard]] auto TakingsOf(const AlikeNumbers& of) const -> Takings;
  // Calls `visit` for each way some values of those `missing` says still lack a
  // number, by kind, take one of the numbers at `place`: with how many of each
  // kind do, how much that takes off the state and the ways there are to, until
  // it answers false.
  template <class Visit>
  void ForEachTaking(
      std::size_t place, const Takings& takings,
      std::span<const std::size_t> missing, const Visit& visit) const;

  // How many values there are of each kind, and each value's kind.
  std::vector<std::size_t> values_of_;
  std::vector<std::size_t> kind_of_;
  // The more of them alike the later, since of the last ones as many are taken
  // as values are left.
  std::vector<AlikeNumbers> numbers_;
  // A state is one number that says how many values of each kind lack a number:
  // the sum of those counts, each times the `step_of_` of its kind.
  std::vector<std::size_t> step_of_;
  std::size_t states_ = 1;
  // The most values that are ever chosen of some that lack a number to take one
  // while others go on lacking one.
  std::size_t most_chosen_ = 0;
  // The ways to choose some of so many, by how many there are and then how many
  // are chosen or are not, whichever is fewer.
  std::vector<std::vector<Natural>> choices_;
  // By the place in `numbers_` and the state, the ways the values that lack a
  // number have of taking those from there on.
  std::vector<std::vector<Natural>> left_;
  // How many words the longest of the counts takes.
  std::size_t words_ = 1;
};

}  // namespace lyra::runtime

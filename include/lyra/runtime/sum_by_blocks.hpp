#pragma once

#include <cstddef>
#include <optional>
#include <span>
#include <vector>

#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/relation_tree.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/ways_by_number.hpp"

namespace lyra::runtime {

// Numbers whose sum is to be one of some, each of them a block of as many
// consecutive numbers and a place in it. What a sum may be is counted in units
// and each block adds as many more than the one before as whole ones fit in its
// length, so that sums of blocks are few however large the sum is. Rounding
// down leaves every solution in, and beside them lists that miss the sum by
// little: a draw takes blocks that are as likely as any others, places at
// random, and is a solution where the sum itself holds (as a knapsack is
// counted by rounding what its items weigh; Dyer, STOC 2003).
//
// Where the sum is to be nearly one number, few places would meet it, so one of
// the numbers is left out of the blocks and taken from those the rest leave it.
//
// With a unit of one each block is a number, and every draw is a solution.
class SumByBlocks {
 public:
  // A number from zero to `most`, and how often the sum counts it.
  struct Summand {
    Integer most = 0;
    Integer times = 0;
  };
  // The numbers of `summands` that make their sum one of `sums`, which are in
  // increasing order; none where there is no list to draw, or where `budget`,
  // which is left with fewer words to read by those it took, does not allow
  // counting them.
  [[nodiscard]] static auto Of(
      std::span<const Summand> summands, const std::vector<IntegerRange>& sums,
      CountingBudget& budget) -> std::optional<SumByBlocks>;

  // How many lists a draw is one of, with those that are no solution.
  [[nodiscard]] auto Count() const -> const Natural& {
    return count_;
  }
  // Whether every list is a solution.
  [[nodiscard]] auto IsExact() const -> bool {
    return is_exact_;
  }
  struct OneDraw {
    // The numbers by the summands; none where they are no solution.
    std::optional<std::vector<Integer>> numbers;
    // How many words were gone through for it.
    std::size_t words = 0;
    // Whether it is no solution for what rounding down leaves in, of which
    // smaller units leave in less, rather than for what the others leave being
    // no whole times the number left out.
    bool is_let_in_by_rounding = false;
  };
  // One list, each as likely as any other.
  auto DrawOnce(DrawRng& rng) const -> OneDraw;
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  class Builder;

  // A summand told by how far it lies from the end that adds the least, so that
  // what it adds is never below zero.
  struct Distance {
    Integer most = 0;
    Integer times = 0;
    // The number it goes down from; none where it goes up from zero.
    std::optional<Integer> down_from;
    // How many numbers a block of it is.
    Integer size = 1;
  };
  // The number the others leave, and how many it may be at the most.
  struct LeftOut {
    std::size_t place = 0;
    Integer choices = 0;
  };

  SumByBlocks(
      std::vector<Distance> distances, std::vector<IntegerRange> sums,
      std::optional<LeftOut> left_out, RelationTree blocks, bool is_exact);

  // The distance that `choice` of those the one left out has beside others that
  // add `added`; none where that is no number of it.
  [[nodiscard]] auto DistanceLeft(
      const LeftOut& of, Integer added, Integer choice) const
      -> std::optional<Integer>;

  std::vector<Distance> distances_;
  // What the distances may add.
  std::vector<IntegerRange> sums_;
  std::optional<LeftOut> left_out_;
  // The block of each distance but the one left out, named by its place.
  RelationTree blocks_;
  bool is_exact_ = false;
  Natural count_;
};

}  // namespace lyra::runtime

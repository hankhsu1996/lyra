#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <variant>
#include <vector>

#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

class WaysByNumber;

// What may still be done to count by number: how many words of counts may be
// kept, and how many read on the way to them.
struct CountingBudget {
  std::size_t kept = 0;
  std::size_t read = 0;
};

// How many ways the numbers in some windows have together, the windows moving
// with a number: what a relation between two numbers leaves of the ways of one
// for each number the other is.
struct WaysInWindows {
  struct Window {
    // Where it lies for the number zero. Of the numbers in it those count that
    // are whole strides of `of` above its least, its greatest one of them.
    IntegerRange range;
    // How many times each of them counts.
    Natural times{1};
  };
  // One of the numbers in the windows, and which window it was taken from.
  struct Taken {
    std::size_t window = 0;
    Integer number = 0;
  };

  const WaysByNumber* of = nullptr;
  // In increasing order of their least numbers, and of their greatest too.
  std::vector<Window> windows;
  // How far the windows move for each number more.
  Integer scale = 1;

  [[nodiscard]] auto At(Integer number) const -> Natural;
  // No less than there are at any number.
  [[nodiscard]] auto Most() const -> Natural;
  // A number taken from the windows as they lie for `number`, each as likely as
  // it has ways, of which there is one.
  [[nodiscard]] auto Draw(Integer number, DrawRng& rng) const -> Taken;

  [[nodiscard]] auto WindowAt(std::size_t window, Integer number) const
      -> IntegerRange {
    const auto& [low, high] = windows[window].range;
    return {.low = low + (scale * number), .high = high + (scale * number)};
  }
  // The places, in order, of the windows that may for some of `numbers` have a
  // number `of` has ways of; every other window has none.
  [[nodiscard]] auto WindowsThatReach(IntegerRange numbers) const
      -> std::vector<std::size_t>;

  // What At gives for each of `numbers`; nothing where that reads more than
  // `words` words, which is left less what was read.
  [[nodiscard]] auto AtEach(IntegerRange numbers, std::size_t& words) const
      -> std::optional<std::vector<Natural>>;

 private:
  // Adds what one window has at each of `numbers`, once, to as many words of
  // `ways` each; false where `words` does not allow it.
  auto AddEach(
      std::size_t window, IntegerRange numbers, std::span<std::uint64_t> ways,
      std::size_t& words) const -> bool;
};

// How many ways each number has, kept by ranges of numbers: over a range the
// ways are a polynomial of the number, so that what is kept follows how the
// numbers are tied and not how many of them there are (a piecewise polynomial
// of one number, as counting the integer points of a polytope gives of any;
// Verdoolaege et al., Algorithmica 48, 2007). A range of few numbers beside the
// terms its polynomial has is listed instead.
//
// What is kept of a range is the sum of the ways of each number and of every
// one a whole number of strides below it, since sums are all that is asked.
class WaysByNumber {
 public:
  // At each number of `numbers`, which are in increasing order, the product of
  // what `factors` have there, one where there are none; at any other, none.
  // Nothing where `budget` does not allow it, which is left less what it took.
  [[nodiscard]] static auto Of(
      std::span<const IntegerRange> numbers,
      std::span<const WaysInWindows> factors, Integer stride,
      CountingBudget& budget) -> std::optional<WaysByNumber>;

  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  friend struct WaysInWindows;

  // The ways of so few numbers beside each other are listed whatever they are,
  // since finding what polynomial they are would take as long.
  static constexpr Integer kNumbersListed = 16;

  [[nodiscard]] auto Stride() const -> Integer {
    return stride_;
  }
  // The ways of the numbers of `range` whole strides above its least, its
  // greatest being one of them.
  [[nodiscard]] auto SumOver(IntegerRange range) const -> Natural;
  // The least of those numbers with which the ways of it and those below come
  // to more than `rank`, where all of them do.
  [[nodiscard]] auto NumberAt(IntegerRange range, Natural rank) const
      -> Integer;
  // The ways of every number together, and no less than any number has.
  [[nodiscard]] auto Total() const -> const Natural& {
    return total_;
  }
  [[nodiscard]] auto Most() const -> const Natural& {
    return most_;
  }

  // The sums number by number, as many words each as every count here takes.
  struct Listed {
    std::vector<std::uint64_t> sums;
  };
  // The sums by how many strides a number lies above the range's least: the
  // coefficients of that many choose nothing, choose one and so on, as many
  // words each, one below zero wrapping.
  struct Polynomial {
    std::vector<std::uint64_t> coefficients;
    // About the terms at the range's greatest, as a part of the sum there, by
    // which a number is guessed.
    std::vector<double> near;
  };
  struct Piece {
    IntegerRange range;
    std::variant<Listed, Polynomial> sums;
    // The sum at the greatest number.
    Natural last;
  };
  // From a number on, up to where the next one starts, the sum up to a number
  // is what a piece has it, by its place, and what lies below the piece; or
  // that is no piece's and the sum stays what it is. Fewer of them meet than
  // pieces do, since at the end of one what follows may hold already.
  struct Formula {
    Integer from = 0;
    std::optional<std::size_t> piece;
  };
  // Numbers over which the ways are one polynomial of so many terms, none where
  // they have to be listed.
  struct Stretch {
    IntegerRange range;
    std::optional<std::size_t> terms;
  };

  // The pieces that hold `number` or lie above it.
  [[nodiscard]] auto PiecesFrom(Integer number) const -> std::span<const Piece>;
  // The piece `number` lies in, if it lies in one.
  [[nodiscard]] auto PieceWith(Integer number) const -> const Piece*;
  // Whether a piece has some of `range`.
  [[nodiscard]] auto Meets(IntegerRange range) const -> bool;
  // The part of `range` that lies in `piece`, a stride apart as it is there.
  [[nodiscard]] auto PartIn(const Piece& piece, IntegerRange range) const
      -> std::optional<IntegerRange>;
  // Adds what SumOver gives to `ways`, which has room for it.
  void AddOver(IntegerRange range, std::span<std::uint64_t> ways) const;
  // Adds what SumOver gives for `range`, for it moved by `scale` and so on, all
  // of them within `piece`, which lists its sums, to as many words of `ways`
  // each.
  void AddRunOver(
      const Piece& piece, const Listed& listed, IntegerRange range,
      Integer scale, std::span<std::uint64_t> ways) const;
  // About how many words SumOver reads for a range as long as `range`.
  [[nodiscard]] auto WordsReadOver(IntegerRange range) const -> std::size_t;
  // The sum up to the number `above` the least that is listed.
  [[nodiscard]] auto SumIn(const Listed& listed, Integer above) const
      -> std::span<const std::uint64_t>;
  // The sum up to `number`, one of `piece`.
  [[nodiscard]] auto SumTo(const Piece& piece, Integer number) const -> Natural;
  // The sum of those a stride and more below `number`.
  [[nodiscard]] auto SumBelow(const Piece& piece, Integer number) const
      -> Natural;
  [[nodiscard]] auto Evaluate(const Polynomial& sums, Integer strides) const
      -> Natural;
  // The least of the numbers of `range`, which lie in `piece`, whose sum is
  // more than `rank`.
  [[nodiscard]] auto FirstPast(
      const Piece& piece, IntegerRange range, const Natural& rank) const
      -> Integer;
  // How many strides above the least of its range a sum of `rank` is reached,
  // within `strides`, looked for by guesses.
  [[nodiscard]] auto FirstPast(
      const Polynomial& sums, const Natural& last, Integer length,
      IntegerRange strides, const Natural& rank) const -> Integer;

  void FindFormulas();
  void FindCountsToASum();
  // The piece whose formula holds at `number`, if one does.
  [[nodiscard]] auto FormulaAt(Integer number) const -> const Piece*;

  // The numbers of `numbers` cut wherever another formula of what a window is
  // of starts to hold for an edge of it. Nothing where that reads more than
  // `words`, which is left less what it read.
  static auto StretchesOf(
      std::span<const IntegerRange> numbers,
      std::span<const WaysInWindows> factors, Integer stride,
      std::size_t& words) -> std::optional<std::vector<Stretch>>;
  // False where that reads more than `words`, which is left less what it read.
  auto AddListed(
      IntegerRange range, std::span<const WaysInWindows> factors,
      std::size_t& words) -> bool;
  void AddPolynomial(
      const Stretch& stretch, std::span<const WaysInWindows> factors);

  Integer stride_ = 1;
  // How many words each count kept here takes.
  std::size_t words_ = 1;
  // In increasing order, no number with ways outside them.
  std::vector<Piece> pieces_;
  std::vector<Formula> formulas_;
  // How many counts give a sum, one where it is listed and otherwise as many as
  // the polynomial has terms: on average over the counts kept, since as many
  // numbers are asked about as it takes to keep them.
  std::size_t counts_to_a_sum_ = 1;
  Natural total_;
  Natural most_;
};

}  // namespace lyra::runtime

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

// How many solutions to come are to make up for what counting more takes.
inline constexpr std::size_t kSolutionsToCome = 64;

// A number that another one decides: where it is for zero, and how far it moves
// for each number more.
struct MovingNumber {
  Integer at_zero = 0;
  Integer slope = 0;

  [[nodiscard]] auto At(Integer number) const -> Integer {
    return at_zero + (slope * number);
  }
  // The least number for which it lies on the other side of `end`, itself the
  // upper side, than for the number below; it has to move.
  [[nodiscard]] auto Crossing(Integer end) const -> Integer {
    return slope > 0 ? CeilingOf(end - at_zero, slope)
                     : FloorOf(at_zero - end, -slope) + 1;
  }

  auto operator==(const MovingNumber&) const -> bool = default;
};

// How many ways the numbers in some windows have together, the windows moving
// with a number: what relations between two numbers leave of the ways of one
// for each number the other is.
struct WaysInWindows {
  struct Window {
    // Its least number and its greatest, which lies no lower wherever it is
    // asked about. Of the numbers between them those count that are whole
    // strides of `of` above the least, the greatest one of them, so where a
    // stride is more than one the two move alike.
    MovingNumber low;
    MovingNumber high;
    // How many times each of them counts.
    Natural times{1};

    [[nodiscard]] auto At(Integer number) const -> IntegerRange {
      return {.low = low.At(number), .high = high.At(number)};
    }

    auto operator==(const Window&) const -> bool = default;
  };
  // One of the numbers in the windows, and which window it was taken from.
  struct Taken {
    std::size_t window = 0;
    Integer number = 0;
  };

  const WaysByNumber* of = nullptr;
  // In increasing order of their least numbers, and of their greatest too,
  // wherever they are asked about.
  std::vector<Window> windows;

  [[nodiscard]] auto At(Integer number) const -> Natural;
  // No less than there are at any number.
  [[nodiscard]] auto Most() const -> Natural;
  // The same of the numbers of `range`, at which this is asked about.
  [[nodiscard]] auto MostOver(IntegerRange range) const -> Natural;
  // A number taken from the windows as they lie for `number`, each as likely as
  // it has ways, which together are `ways` and not none.
  [[nodiscard]] auto Draw(
      Integer number, const Natural& ways, DrawRng& rng) const -> Taken;

  // The places, in order, of the windows that may for some of `numbers` have a
  // number `of` has ways of; every other window has none.
  [[nodiscard]] auto WindowsThatReach(IntegerRange numbers) const
      -> std::vector<std::size_t>;

  // What At gives for each of `numbers`; nothing where that reads more than
  // `words` words, which is left less what was read.
  [[nodiscard]] auto AtEach(IntegerRange numbers, std::size_t& words) const
      -> std::optional<std::vector<Natural>>;

 private:
  // Calls `visit` with the place of each window that WindowsThatReach gives, in
  // order, until it answers false.
  template <class Visit>
  void ForEachThatReaches(IntegerRange numbers, const Visit& visit) const;
  // Adds what one window has at each of `numbers`, once, to as many words of
  // `ways` each; false where `words` does not allow it.
  auto AddEach(
      std::size_t window, IntegerRange numbers, std::span<std::uint64_t> ways,
      std::size_t& words) const -> bool;
};

// The ways of a sum less one of its values, where that value has ways of its
// own: at a number, over every number of `each`, its ways times those `rest`
// has `times` it further on. Both have a stride of one.
struct WaysOfSum {
  const WaysByNumber* each = nullptr;
  const WaysByNumber* rest = nullptr;
  Integer times = 1;

  // The ways of each of `numbers`; nothing where that reads more than `words`
  // words, which is left less what was read. Where the ways of `each` are a
  // polynomial over some of its numbers, those are added all at once from sums
  // of what `rest` has, sums of those and so on, so that a number costs the
  // terms of the polynomial and not the numbers it is over.
  [[nodiscard]] auto AtEach(IntegerRange numbers, std::size_t& words) const
      -> std::optional<std::vector<Natural>>;
  // One of the numbers of `each` that `number` is brought on by, each as likely
  // as it has ways, which together are `ways` and not none. Adds to `words` how
  // many are read where the numbers are gone through.
  [[nodiscard]] auto Draw(
      Integer number, const Natural& ways, DrawRng& rng,
      std::size_t& words) const -> Integer;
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
  // Some numbers, in increasing order, each of which has the product of what
  // `factors` have there, one way where there are none.
  struct Product {
    std::vector<IntegerRange> numbers;
    std::vector<const WaysInWindows*> factors;
  };

  // The ways `products` give their numbers, each product's lying past those
  // before it; any other number has none. Nothing where `budget` does not allow
  // it, which is left less what it took.
  [[nodiscard]] static auto Of(
      std::span<const Product> products, Integer stride, CountingBudget& budget)
      -> std::optional<WaysByNumber>;
  // The same of the ways `sum` gives each of `numbers`.
  [[nodiscard]] static auto Of(
      const WaysOfSum& sum, IntegerRange numbers, CountingBudget& budget)
      -> std::optional<WaysByNumber>;

  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  friend struct WaysInWindows;
  friend struct WaysOfSum;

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
    // The ways of every number below the range together. Where the stride is
    // one, sums go on from a piece to the next by it, so that a range of
    // numbers costs its two ends; a longer stride has as many sums to go on
    // from as numbers in it.
    Natural before;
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
  // The pieces that hold some of the numbers from the least of `range` to its
  // greatest.
  [[nodiscard]] auto PiecesOver(IntegerRange range) const
      -> std::span<const Piece>;
  // Whether a piece has some of `range`.
  [[nodiscard]] auto Meets(IntegerRange range) const -> bool;
  // The part of `range` that lies in `piece`, a stride apart as it is there.
  [[nodiscard]] auto PartIn(const Piece& piece, IntegerRange range) const
      -> std::optional<IntegerRange>;
  // Adds what SumOver gives to `ways`, which has room for it.
  void AddOver(IntegerRange range, std::span<std::uint64_t> ways) const;
  // The same of what `piece` has of `range`.
  void AddOver(
      const Piece& piece, IntegerRange range,
      std::span<std::uint64_t> ways) const;
  // Adds what SumOver gives for `window` at `number`, at the next number and so
  // on, all of them within `piece`, which lists its sums, to as many words of
  // `ways` each.
  void AddRunOver(
      const Piece& piece, const Listed& listed,
      const WaysInWindows::Window& window, Integer number,
      std::span<std::uint64_t> ways) const;
  // About how many words SumOver reads for a range as long as `range`.
  [[nodiscard]] auto WordsReadOver(IntegerRange range) const -> std::size_t;
  // The sum up to the number `above` the least that is listed.
  [[nodiscard]] auto SumIn(const Listed& listed, Integer above) const
      -> std::span<const std::uint64_t>;
  // How many strides go into `distance`, which most often need no division.
  [[nodiscard]] auto StridesIn(Integer distance) const -> Integer {
    return stride_ == 1 ? distance : distance / stride_;
  }
  // The ways of every number up to `number` together, for a stride of one.
  [[nodiscard]] auto SumUpTo(Integer number) const -> Natural;
  // The sum up to `number`, one of `piece`.
  [[nodiscard]] auto SumTo(const Piece& piece, Integer number) const -> Natural;
  // The sum of those a stride and more below `number`.
  [[nodiscard]] auto SumBelow(const Piece& piece, Integer number) const
      -> Natural;
  // What `sums` is at so many strides.
  [[nodiscard]] auto Evaluate(const Polynomial& sums, Integer strides) const
      -> Natural;
  // The same where every count is one word, which most draws read, so it holds
  // no memory of its own; none where the choices of the strides do not fit two.
  [[nodiscard]] static auto EvaluateInWord(
      const Polynomial& sums, Integer strides) -> std::optional<std::uint64_t>;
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

  // The numbers of `product` cut wherever another formula of what a window is
  // of starts to hold for an edge of it. Nothing where that reads more than
  // `words`, which is left less what it read.
  static auto StretchesOf(
      const Product& product, Integer stride, std::size_t& words)
      -> std::optional<std::vector<Stretch>>;
  // Lists `ways`, those of each of `range`.
  void List(IntegerRange range, std::vector<Natural> ways);
  // False where that reads more than `words`, which is left less what it read.
  auto AddListed(
      IntegerRange range, std::span<const WaysInWindows* const> factors,
      std::size_t& words) -> bool;
  void AddPolynomial(
      const Stretch& stretch, std::span<const WaysInWindows* const> factors);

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

#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <vector>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

// The values some terms take together where some conditions hold, counted so
// that each can be drawn as likely as any other (LRM 18.5.9). Built once, it is
// never changed, so any number of draws may read it at once, and what it is
// follows from the terms and the budget alone.
//
// Counting is over whole values. What each value may be is narrowed by what is
// asked of it alone and by the bounds of the sums it stands in; values no
// relation ties are counted apart and their counts multiplied; and of what is
// left tied, one linear relation is counted by its partial sums, a condition
// whose decision diagram is small by the diagram, and any other by fixing one
// value to each number it may be, which leaves it simpler, and adding the
// counts up (search with component analysis and caching; Bayardo and
// Pehoushek, AAAI 2000; Sang et al., SAT 2004). Numbers nothing tells apart are
// counted once, and so is a component met again under other numbers.
//
// What the count found is kept as it was found -- which parts it fell into,
// which value was fixed and how many solutions each number has -- so a draw
// follows it down and works nothing out (Sharma, Gupta, Roy and Meel, LPAR-22,
// 2018).
//
// A part that costs too much to count is drawn where only some of what is asked
// of it holds, and each draw kept only where the rest does too, which is as
// uniform. A part none of whose draws is seen to be kept is drawn otherwise:
// from one solution found at random, many of its values at a time are drawn
// again beside the others as they are, over and over. That always gives a
// solution, but does not promise each of them an equal chance.
//
// What counting and drawing cost is spent from the call's work.
class CountedSolutions {
 public:
  // The values the roots of `text` from `conditions` on take together where all
  // the roots before are true.
  CountedSolutions(
      const NumberedTerms& text, std::size_t conditions,
      const QuestionBudget& budget, RandomizeWork& work);
  CountedSolutions(const CountedSolutions&) = delete;
  auto operator=(const CountedSolutions&) -> CountedSolutions& = delete;
  CountedSolutions(CountedSolutions&&) noexcept;
  auto operator=(CountedSolutions&&) noexcept -> CountedSolutions&;
  ~CountedSolutions();

  // One of the values; none where nothing makes the conditions hold.
  [[nodiscard]] auto Draw(DrawRng& rng, RandomizeWork& work) const
      -> std::optional<std::vector<TermValue>>;
  // Whether each is as likely to be drawn as any other.
  [[nodiscard]] auto Uniform() const -> bool;
  // How many there are; none where some part was not counted.
  [[nodiscard]] auto Count() const -> std::optional<Natural>;
  // About how many bytes it holds.
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  struct Counted;

  std::unique_ptr<const Counted> counted_;
};

// What can hold beside the roots of `text` before `conditions`, all of which
// are true, asked of the roots from there on and found by trying few numbers.
// None where it takes more, which is then a question for a solver: one costs
// more to be told a small question than the question is worth, and far less
// than the search does past it.

// Which of the roots asked about can be true, each alone.
[[nodiscard]] auto PossibleBySearch(
    const NumberedTerms& text, std::size_t conditions, RandomizeWork& work)
    -> std::optional<std::vector<bool>>;

// Which of the roots asked about are true, each in turn where it can be beside
// those before it that are; none where nothing makes the conditions hold.
struct KeptConditions {
  std::optional<std::vector<bool>> each;
};
[[nodiscard]] auto KeptBySearch(
    const NumberedTerms& text, std::size_t conditions, RandomizeWork& work)
    -> std::optional<KeptConditions>;

// The largest number each of the roots asked about takes, each alone; none
// where nothing makes the conditions hold. They are at most a word wide and
// read as unsigned.
struct LargestNumbers {
  std::optional<std::vector<std::uint64_t>> each;
};
[[nodiscard]] auto LargestBySearch(
    const NumberedTerms& text, std::size_t conditions, RandomizeWork& work)
    -> std::optional<LargestNumbers>;

}  // namespace lyra::runtime

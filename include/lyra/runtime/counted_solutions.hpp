#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <memory>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

class CountedSolutions;

// Some conditions and, after them, the terms asked about where all of them are
// true.
struct ConditionedTerms {
  NumberedTerms text;
  // How many of the roots are conditions.
  std::size_t conditions = 0;

  auto operator==(const ConditionedTerms&) const -> bool = default;

  struct Hash {
    auto operator()(const ConditionedTerms& stated) const -> std::size_t;
  };
};

// Answers what values a part of a problem takes together, the part stated by
// itself, within a budget.
using PartAnswers = std::function<std::shared_ptr<const CountedSolutions>(
    const ConditionedTerms& part, const QuestionBudget& budget)>;

// The values some terms take together where some conditions hold, found so that
// each can be drawn as likely as any other (LRM 18.5.9). Built once, it is
// never changed, so any number of draws may read it at once, and what it is
// follows from the terms and the budget alone.
//
// What each value may be is narrowed by what is asked of it alone and by the
// bounds of the sums it stands in, and what no relation ties is answered apart.
// Of what is left tied there are two ways to give every solution an equal
// chance. One counts them all, over whole values: relations that tie the values
// in a tree, be they sums, products of two or that some all differ, by how many
// ways each number of a value can be completed, a condition whose decision
// diagram is small by the diagram, and any other by fixing one value to each
// number it may be, which leaves it simpler, and adding the counts up (search
// with component analysis and caching; Bayardo and Pehoushek, AAAI 2000; Sang
// et al., SAT 2004). Numbers nothing tells apart are counted once, and so is a
// component met again under other numbers. The other counts the solutions of
// some of the relations, and keeps a draw of those only where the rest hold
// too.
//
// Which way is cheap shows only by trying, and either may cost any number of
// times what the other does. So they take turns, each within little work and
// then within some times more (as CaDiCaL takes turns between two ways of
// searching, by the work each does), which costs some times what the cheaper
// one needs.
//
// What a count found is kept as it was found -- which parts it fell into, which
// value was fixed and how many solutions each number has -- so a draw follows
// it down and works nothing out (Sharma, Gupta, Roy and Meel, LPAR-22, 2018).
//
// A part neither way answers is drawn otherwise: from one solution found at
// random, many of its values at a time are drawn again beside the others as
// they are, over and over. That always gives a solution, but does not promise
// each of them an equal chance.
//
// What counting and drawing cost is spent from the call's work.
class CountedSolutions {
 public:
  // The values asked about, each part of them being what `parts` answers. One
  // that several parts of it say alike is asked of `parts` once.
  CountedSolutions(
      const ConditionedTerms& stated, const QuestionBudget& budget,
      const PartAnswers& parts, RandomizeWork& work);
  // The values asked about, worked out here.
  CountedSolutions(
      const ConditionedTerms& stated, const QuestionBudget& budget,
      RandomizeWork& work);
  CountedSolutions(const CountedSolutions&) = delete;
  auto operator=(const CountedSolutions&) -> CountedSolutions& = delete;
  CountedSolutions(CountedSolutions&&) noexcept;
  auto operator=(CountedSolutions&&) noexcept -> CountedSolutions&;
  ~CountedSolutions();

  // One of the values; none where nothing makes the conditions hold.
  [[nodiscard]] auto Draw(DrawRng& rng, RandomizeWork& work) const
      -> std::optional<std::vector<TermValue>>;
  // Adds the same to `drawn`, where each term asked about is at most a word
  // wide, as the numbers of `named` in turn; false where there is none.
  [[nodiscard]] auto DrawNumbers(
      std::span<const LeafId> named, DrawRng& rng, RandomizeWork& work,
      std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const -> bool;
  // Whether nothing makes the conditions hold.
  [[nodiscard]] auto Empty() const -> bool;
  // Whether each is as likely to be drawn as any other.
  [[nodiscard]] auto Uniform() const -> bool;
  // About how many bytes it holds.
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  struct Counted;

  std::unique_ptr<const Counted> counted_;
};

// How many values the terms asked about take together; none where counting them
// takes more than the budget.
[[nodiscard]] auto CountWithinBudget(
    const ConditionedTerms& stated, const QuestionBudget& budget,
    RandomizeWork& work) -> std::optional<Natural>;

// The conditions of a question, and more of the terms it asks about taken one
// at a time, each a condition itself. What those taken leave each value, and a
// solution of them, are kept between questions (as a satisfiability solver
// keeps its clauses and the last value of each variable), so asking about one
// more costs what is tied to the values it reads and not all that is held.
//
// An answer is found by trying few numbers, and is none where it takes more,
// which is then a question for a solver: one costs more to be told a small
// question than the question is worth, and far less than the search does past
// it.
class SearchedConditions {
 public:
  SearchedConditions(const ConditionedTerms& stated, RandomizeWork& work);
  // What `other` holds, further questions of which spend of `work`.
  SearchedConditions(const SearchedConditions& other, RandomizeWork& work);
  SearchedConditions(const SearchedConditions&) = delete;
  auto operator=(const SearchedConditions&) -> SearchedConditions& = delete;
  SearchedConditions(SearchedConditions&&) noexcept;
  auto operator=(SearchedConditions&&) noexcept -> SearchedConditions&;
  ~SearchedConditions();

  // Whether the conditions can hold together. The questions below are asked
  // only where they can.
  [[nodiscard]] auto Hold() const -> std::optional<bool>;
  // Whether the term at `asked` among those asked about can be true beside
  // every one taken.
  [[nodiscard]] auto Satisfiable(std::size_t asked) -> std::optional<bool>;
  // Takes the term at `asked`, which can be true beside every one taken.
  void Require(std::size_t asked);
  // About how many bytes it holds.
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  struct Held;

  std::unique_ptr<Held> held_;
};

// The largest number each of the terms asked about takes, each alone; none
// where nothing makes the conditions hold. They are at most a word wide and
// read as unsigned.
struct LargestNumbers {
  std::optional<std::vector<std::uint64_t>> each;
};
[[nodiscard]] auto LargestBySearch(
    const ConditionedTerms& stated, RandomizeWork& work)
    -> std::optional<LargestNumbers>;

}  // namespace lyra::runtime

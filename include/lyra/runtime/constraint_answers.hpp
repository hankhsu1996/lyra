#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <span>
#include <vector>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

class CountedSolutions;
struct DrawKind;

// The questions a call asks of its constraints, each of some conditions over
// whole values. An answer follows from the text of the question alone -- the
// conditions, numbered by themselves, what is asked of them, and how much work
// may go into it -- so it is the same whatever was asked before (LRM 18.14),
// and a question met again is answered by what was worked out then. How one is
// worked out, over whole values or over their bits, shows nowhere outside.
//
// Each question spends of the call's work what working its answer out takes,
// the same whether it was worked out before or not, so whether a call stops for
// want of work does not depend on what was asked before it either.

// A value of each term asked for, and whether every other set of values they
// take together was as likely.
struct DrawnValues {
  std::vector<TermValue> values;
  bool uniform;
};

// The values some terms take together where some conditions hold, to draw from.
// It is never changed, so any number of draws may read it at once.
class ValuesToDraw {
 public:
  // The values `asked` take together where every one of `conditions` holds,
  // each as likely to be drawn as another (LRM 18.5.9) wherever the budget of
  // the question finds how.
  ValuesToDraw(
      ConstraintTerms& terms, std::span<const TermId> conditions,
      std::span<const TermId> asked, RandomizeWork& work);

  // One of them; none where nothing makes the conditions hold.
  [[nodiscard]] auto Draw(DrawRng& rng, RandomizeWork& work) const
      -> std::optional<DrawnValues>;
  // About how many bytes it holds, which other questions may share.
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  std::shared_ptr<const CountedSolutions> solutions_;
  // What a draw is counted as; none in a run that does not count its work.
  std::shared_ptr<const DrawKind> kind_;
};

// How many values `asked` take together where every one of `conditions` holds;
// none where they cannot be counted within the budget of the question.
[[nodiscard]] auto CountValues(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, RandomizeWork& work)
    -> std::optional<Natural>;

// Every value `asked` take together where every one of `conditions` holds, in
// an order the question alone decides; none where there are more than `limit`.
[[nodiscard]] auto ValuesUpTo(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, std::size_t limit, RandomizeWork& work)
    -> std::optional<std::vector<std::vector<TermValue>>>;

// Which of `candidates` can hold where every one of `conditions` does, each
// asked about alone.
[[nodiscard]] auto PossibleAmong(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> candidates, RandomizeWork& work)
    -> std::vector<bool>;

// Which of `ranked` are kept, each in turn where it can hold with every one of
// `conditions` and those kept before it (LRM 18.5.13.1); none where
// `conditions` cannot hold together.
[[nodiscard]] auto KeptAmong(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> ranked, RandomizeWork& work)
    -> std::optional<std::vector<bool>>;

// Some conditions, and candidates taken one at a time beside them. What the
// conditions and the first candidate taken leave is an answer like any other
// and is worked out once, each question after it goes on from what is held
// then, and what some call was answered after the same questions is not worked
// out again. It lasts no longer than the call whose work it spends, nor than
// the terms.
class HeldConditions {
 public:
  HeldConditions(
      ConstraintTerms& terms, std::span<const TermId> conditions,
      std::vector<TermId> candidates, RandomizeWork& work);
  HeldConditions(const HeldConditions&) = delete;
  auto operator=(const HeldConditions&) -> HeldConditions& = delete;
  HeldConditions(HeldConditions&&) = delete;
  auto operator=(HeldConditions&&) -> HeldConditions& = delete;
  ~HeldConditions();

  // Takes `candidate`, one of the candidates, where it can hold beside the
  // conditions and every one taken, and answers whether it can.
  auto Take(TermId candidate) -> bool;
  // Takes `candidate`, which can hold beside them where they can hold
  // themselves.
  void Require(TermId candidate);

 private:
  struct State;

  std::unique_ptr<State> state_;
};

// The largest value each of `numbers`, at most a word wide, takes where every
// one of `conditions` holds, read as unsigned and asked about alone; none where
// they cannot hold together.
[[nodiscard]] auto LargestOfEach(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> numbers, RandomizeWork& work)
    -> std::optional<std::vector<std::uint64_t>>;

}  // namespace lyra::runtime

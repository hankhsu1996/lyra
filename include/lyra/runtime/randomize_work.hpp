#pragma once

#include <algorithm>
#include <cstddef>
#include <optional>

namespace lyra::runtime {

// How much one question of a call plans to do for an answer that gives every
// solution an equal chance, before it settles for one that does not: how many
// nodes the largest decision diagram it tries may make, and how much work it
// sets out with. Each way that is tried may take a share of that work and no
// more, so that where none does, about as much was spent. It is part of what is
// asked, so the answer follows from the question.
struct QuestionBudget {
  std::size_t nodes = 0;
  std::size_t work = 0;

  auto operator==(const QuestionBudget&) const -> bool = default;
};

// The work one call of `randomize()` may still do. No method answers in
// reasonable time whether every constraint has a solution, nor how many, so a
// call that has done all it may stops as a limit of the tool, which says
// nothing about whether there is a solution.
//
// Work is counted and never timed, so a call stops at the same place on every
// machine and in every run. Its unit is the visit of one term of a constraint,
// and everything else a call does is counted as the visits that take about as
// long (as Z3's `rlimit` and cvc5's `--rlimit` count a solver's steps).
class RandomizeWork {
 public:
  // The work of a call that may do `limit` of it, and each of whose questions
  // may plan on `most_of_one`.
  RandomizeWork(const QuestionBudget& most_of_one, std::size_t limit)
      : most_of_one_(most_of_one), limit_(limit) {
  }

  [[nodiscard]] auto NodeBudget() const -> std::size_t {
    return most_of_one_.nodes;
  }
  [[nodiscard]] auto Spent() const -> std::size_t {
    return spent_;
  }
  [[nodiscard]] auto Left() const -> std::size_t {
    return limit_ - spent_;
  }
  // What the next question of the call may plan on. The last quarter of what
  // the call may do is not planned on, and is there to find the questions still
  // to come a solution at all, for which each of them plans on little. A plan
  // shrinks in few large steps, so that calls asking the same question mostly
  // plan the same for it and one answer serves them.
  [[nodiscard]] auto NextQuestion() const -> QuestionBudget {
    if (planned_.has_value()) {
      return *planned_;
    }
    constexpr std::size_t kStep = 8;
    // How much of its work a question may need for each node of its diagrams.
    constexpr std::size_t kWorkToANode = 16;
    const std::size_t least = most_of_one_.work / (kStep * kStep);
    const std::size_t planned_on = Left() - std::min(Left(), limit_ / 4);
    std::size_t work = most_of_one_.work;
    while (work > planned_on && work > least) {
      work /= kStep;
    }
    return {
        .nodes = std::min(most_of_one_.nodes, work / kWorkToANode),
        .work = work};
  }

  // Work of its own that may do as much as is left of this, and every question
  // of which plans on `planned`, however much of it was done before, so what it
  // finds follows from what is asked and `planned`.
  [[nodiscard]] auto EachPlanning(const QuestionBudget& planned) const
      -> RandomizeWork {
    RandomizeWork work(most_of_one_, Left());
    work.planned_ = planned;
    return work;
  }

  // Does `visits` of work, stopping the simulation where fewer are left.
  void Spend(std::size_t visits) {
    if (visits > Left()) {
      Stop();
    }
    spent_ += visits;
  }

 private:
  [[noreturn]] void Stop() const;

  QuestionBudget most_of_one_;
  std::size_t limit_;
  std::size_t spent_ = 0;
  // What every question plans on, where that is fixed.
  std::optional<QuestionBudget> planned_;
};

}  // namespace lyra::runtime

#pragma once

#include <cstddef>
#include <cstdint>
#include <span>
#include <vector>

#include "lyra/runtime/evaluation_attempts.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/timer.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

class AssertionControl;
class RuntimeEffects;

// The one evaluation an expect statement starts (LRM 16.17), told of what it
// advances on while its process waits: each occurrence of the clock is one
// more tick for the Observed region of the time step it happened in to
// evaluate (LRM 16.5), and each change to what a condition tested between
// ticks reads is one more moment the disable condition is tested at, in the
// Active region after it (LRM 16.12), and one more at which the asynchronous
// abort conditions are, as the next time step samples them (LRM 16.12.14).
// None wakes anyone; the process is woken once, by the answer,
// which lands it after the Observed region that settled it. The attempt's
// closure is code of the waiting body, bound to its frame, which the frame
// outlives because this is held by a wait in it -- ending the wait takes
// whatever is still queued off its queue.
class PropertyEvaluation {
 public:
  PropertyEvaluation(
      RuntimeEffects& effects, std::span<const Trigger* const> clock,
      std::span<const Trigger* const> read_between_ticks,
      std::span<const std::int64_t> program, const AssertionControl* control);

  PropertyEvaluation(const PropertyEvaluation&) = delete;
  auto operator=(const PropertyEvaluation&) -> PropertyEvaluation& = delete;
  // Non-movable: the places it watches point at its memberships.
  PropertyEvaluation(PropertyEvaluation&&) = delete;
  auto operator=(PropertyEvaluation&&) -> PropertyEvaluation& = delete;
  ~PropertyEvaluation() = default;

  // The closure of the one attempt, given once the wait holding this exists,
  // since it is code of the waiting body that reaches back into it. The
  // attempt has matured from here on, and its first evaluation is at the next
  // tick of the clock (LRM 16.17).
  void Bind(EvaluationAttempt::Closure closure);

  // An occurrence reached one of the places this watches.
  void Reached(const WaitMembership& membership);

  [[nodiscard]] auto Attempts() -> EvaluationAttempts& {
    return attempts_;
  }

  // Whether the attempt has succeeded or failed.
  [[nodiscard]] auto Answered() const -> bool;

  // Whether the disable condition held: the evaluation answers nothing, so
  // nothing is evaluated again and the process is never woken (LRM 16.12,
  // 16.17).
  [[nodiscard]] auto Disabled() const -> bool;

  // Where the answer is reported, which the wait enrols on.
  [[nodiscard]] auto Answers() -> IntrusiveHList<WaitMembership>& {
    return answers_;
  }

 private:
  void Watch(const Trigger& trigger);
  void Step();
  void Test();
  void Abort();
  void Settled();

  RuntimeEffects* effects_;
  EvaluationAttempts attempts_;
  // One block, never resized, because the places watched point at these.
  std::vector<WaitMembership> memberships_;
  std::size_t watched_ = 0;
  // How many of the memberships, from the first, are the clock's, which is
  // what tells a tick from a change a condition tested between ticks reads.
  std::size_t clock_watched_;
  IntrusiveHList<WaitMembership> answers_;
  std::vector<std::int64_t> program_;
  const AssertionControl* control_;
  Timer stepping_;
  Timer testing_;
  Timer aborting_;
  // The ticks the clock reached since the Observed region last stepped.
  std::uint64_t pending_ticks_ = 0;
  bool abort_pending_ = false;
};

// The wait an expect statement stops at, holding its evaluation of a property
// and woken by its answer alone. LRM 12.4.2.1 names an event control and a
// wait statement as the points a process flushes its violation reports at, and
// an expect is neither.
class PropertyEvaluationAwaiter final : public StateAwaiter {
 public:
  PropertyEvaluationAwaiter(
      RuntimeEffects& effects, std::span<const Trigger* const> clock,
      std::span<const Trigger* const> read_between_ticks,
      std::span<const std::int64_t> program, const AssertionControl* control);
  PropertyEvaluationAwaiter(const PropertyEvaluationAwaiter&) = delete;
  auto operator=(const PropertyEvaluationAwaiter&)
      -> PropertyEvaluationAwaiter& = delete;
  PropertyEvaluationAwaiter(PropertyEvaluationAwaiter&&) = delete;
  auto operator=(PropertyEvaluationAwaiter&&)
      -> PropertyEvaluationAwaiter& = delete;
  ~PropertyEvaluationAwaiter() override;

  // The attempt the evaluation holds.
  [[nodiscard]] auto Attempts() -> EvaluationAttempts*;

  // Hands the evaluation the closure of its one attempt.
  void Bind(EvaluationAttempt::Closure closure);

 private:
  [[nodiscard]] auto Holds() const -> bool override;

  PropertyEvaluation evaluation_;
};

// The wait of an expect statement whose property is `program`, under the
// statement's `control`. The leaves are read here and not kept, laid out in
// one array or each where its builder left it.
auto WaitOnPropertyEvaluation(
    RuntimeEffects& effects, std::span<const Trigger> clock,
    std::span<const Trigger> read_between_ticks,
    std::span<const std::int64_t> program, const AssertionControl* control)
    -> PropertyEvaluationAwaiter;
auto WaitOnPropertyEvaluation(
    RuntimeEffects& effects, std::span<const Trigger* const> clock,
    std::span<const Trigger* const> read_between_ticks,
    std::span<const std::int64_t> program, const AssertionControl* control)
    -> PropertyEvaluationAwaiter;

}  // namespace lyra::runtime

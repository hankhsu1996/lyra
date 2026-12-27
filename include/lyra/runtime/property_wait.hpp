#pragma once

#include <cstdint>
#include <optional>
#include <span>
#include <vector>

#include "lyra/runtime/evaluation_table.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/timer.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

class AccessReport;
class RuntimeEffects;

// The wait an expect statement stops at, for the answer of the one evaluation
// of its property that reaching the statement starts (LRM 16.17). The
// evaluation is code of the waiting body over storage of its frame, called here
// while the process waits: once in the Observed region of each time step a
// clock of the property ticks in (LRM 16.5), however many tick in it, and once
// in the Active region after each change to what a condition tested between
// ticks reads (LRM 16.12). It says when it has come to an answer, which is the
// one thing that wakes the process, after the Observed region that settled it.
// The process may be suspended meanwhile, which stops nothing here, and asks
// for the answer as it resumes (LRM 9.7).
//
// LRM 12.4.2.1 names an event control and a wait statement as the points a
// process flushes its violation reports at, and an expect is neither.
class PropertyEvaluationAwaiter final : public Awaiter {
 public:
  // Watches each place of `clocks` and of `read_between_ticks` from what it
  // holds now. The leaf of `clocks` at one position is of the clocking event of
  // the property's clock `clock_of_leaf` names at it.
  PropertyEvaluationAwaiter(
      RuntimeEffects& effects, std::span<const Trigger> clocks,
      std::span<const std::int64_t> clock_of_leaf,
      std::span<const Trigger> read_between_ticks);
  PropertyEvaluationAwaiter(const PropertyEvaluationAwaiter&) = delete;
  auto operator=(const PropertyEvaluationAwaiter&)
      -> PropertyEvaluationAwaiter& = delete;
  // Non-movable: the places it watches point at its memberships.
  PropertyEvaluationAwaiter(PropertyEvaluationAwaiter&&) = delete;
  auto operator=(PropertyEvaluationAwaiter&&)
      -> PropertyEvaluationAwaiter& = delete;
  ~PropertyEvaluationAwaiter() override = default;

  // The evaluations in flight inside the property, which the code of the
  // evaluation keeps.
  [[nodiscard]] auto Table() -> EvaluationTable*;

  // `step` takes the evaluation through a time step.
  void BindStep(OwnedCall step);

  // `test` tests what is tested between ticks.
  void BindTest(OwnedCall test);

  // Watches what the test just made reached, as `report` holds it, in place of
  // what the test before it did, leaving the report empty. It is for a
  // condition where only evaluating it tells what it reads.
  void Watch(AccessReport* report);

  // Whether the clock `clock` has ticked since this was last asked of it.
  [[nodiscard]] auto TakeTick(std::uint64_t clock) -> bool;

  // Takes the evaluation through this time step, or through the next, whether
  // or not a clock ticks in it.
  void StepInThisSlot();
  void StepAtNextSlot();

  // The evaluation has come to its answer, and the process goes on.
  void Answer();

  // The evaluation is disabled: it answers nothing, so the process is never
  // woken (LRM 16.12, 16.17).
  void Abandon();

  // An occurrence reached one of the places this watches. Whether it is an
  // event is the waiting process's to evaluate (LRM 4.5), so a failure in
  // evaluating it is settled here and leaves what made the change alone.
  void Reached(const WaitMembership& membership);

  // The process carries on where the evaluation has answered, and otherwise
  // waits for the answer.
  void Stop(Stopping& stopping) override;

 private:
  // The clock `membership` hears tick, none where it hears a change a condition
  // tested between ticks reads.
  [[nodiscard]] auto ClockHeardBy(const WaitMembership& membership) const
      -> std::optional<std::uint64_t>;

  // Nothing is watched or stepped any more.
  void Finish();

  // No step or test already due runs, while the places go on being watched.
  void StopStepping();

  RuntimeEffects* effects_;
  EvaluationTable table_;
  // Sized once, because the places watched point at these.
  std::vector<WaitMembership> memberships_;
  // Those of what the last test reached, sized anew at each.
  std::vector<WaitMembership> reached_by_test_;
  // The clock each of the memberships, from the first, is of, as many as there
  // are of clocks, which is what tells a tick from a change a condition tested
  // between ticks reads.
  std::vector<std::uint64_t> clock_of_;
  std::vector<bool> ticked_;
  Timer stepping_;
  Timer testing_;
  Timer next_slot_;
  bool next_slot_pending_ = false;
  bool answered_ = false;
  // A failure ended the evaluation. The places go on being watched, since they
  // are being walked where it is met, and what reaches them does nothing.
  bool failed_ = false;
};

// The wait of an expect statement, watching as its constructor says. The leaves
// are read here and not kept.
auto WaitOnPropertyEvaluation(
    RuntimeEffects& effects, std::span<const Trigger> clocks,
    std::span<const std::int64_t> clock_of_leaf,
    std::span<const Trigger> read_between_ticks) -> PropertyEvaluationAwaiter;

}  // namespace lyra::runtime

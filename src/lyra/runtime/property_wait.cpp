#include "lyra/runtime/property_wait.hpp"

#include <cstddef>
#include <cstdint>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/evaluation_attempts.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/property_answer.hpp"
#include "lyra/support/region.hpp"

namespace lyra::runtime {

PropertyEvaluation::PropertyEvaluation(
    RuntimeEffects& effects, std::span<const Trigger* const> clock,
    std::span<const Trigger* const> read_between_ticks,
    std::span<const std::int64_t> program, const AssertionControl* control)
    : effects_(&effects),
      memberships_(clock.size() + read_between_ticks.size()),
      clock_watched_(clock.size()),
      program_(program.begin(), program.end()),
      control_(control) {
  for (const Trigger* trigger : clock) {
    Watch(*trigger);
  }
  for (const Trigger* trigger : read_between_ticks) {
    Watch(*trigger);
  }
  // What a tick is measured from is what each clock expression is worth where
  // the evaluation begins (LRM 9.4.2), and so is a change of a part a
  // condition tested between ticks reads whose value its leaf compares (LRM
  // 16.12, 16.12.14).
  for (const WaitMembership& membership : memberships_) {
    ArmItsObservation(membership);
  }
  stepping_.Bind([this] { Step(); });
  testing_.Bind([this] { Test(); });
  aborting_.Bind([this] { Abort(); });
}

void PropertyEvaluation::Watch(const Trigger& trigger) {
  EnrolOnPlace(
      memberships_[watched_++], Observer(this), WritesTold::kEach, trigger);
}

void PropertyEvaluation::Bind(EvaluationAttempt::Closure closure) {
  attempts_.Hold(program_, control_);
  attempts_.Mature(std::move(closure));
}

auto PropertyEvaluation::Answered() const -> bool {
  switch (static_cast<support::AttemptAnswer>(attempts_.Answer())) {
    case support::AttemptAnswer::kPending:
    case support::AttemptAnswer::kDisabled:
      return false;
    case support::AttemptAnswer::kHolds:
    case support::AttemptAnswer::kFails:
      return true;
  }
  throw InternalError("PropertyEvaluation: unknown attempt answer");
}

auto PropertyEvaluation::Disabled() const -> bool {
  switch (static_cast<support::AttemptAnswer>(attempts_.Answer())) {
    case support::AttemptAnswer::kDisabled:
      return true;
    case support::AttemptAnswer::kPending:
    case support::AttemptAnswer::kHolds:
    case support::AttemptAnswer::kFails:
      return false;
  }
  throw InternalError("PropertyEvaluation: unknown attempt answer");
}

void PropertyEvaluation::Reached(const WaitMembership& membership) {
  if (Disabled() || Answered() || !ReachingIsAnEvent(membership)) {
    return;
  }
  const auto position =
      static_cast<std::size_t>(&membership - memberships_.data());
  if (position < clock_watched_) {
    ++pending_ticks_;
    stepping_.ArmNow(*effects_, support::Region::kObserved);
    return;
  }
  testing_.ArmNow(*effects_, support::Region::kActive);
}

void PropertyEvaluation::Step() {
  // Every tick the clock reached since the last of these is a step of its
  // own, all over this time step's sampled values.
  while (pending_ticks_ != 0 && !Disabled() && !Answered()) {
    --pending_ticks_;
    attempts_.Tick();
  }
  pending_ticks_ = 0;
  Settled();
}

void PropertyEvaluation::Test() {
  if (Disabled() || Answered()) {
    return;
  }
  attempts_.TestDisable();
  Settled();
  // An abort condition is read from sampled values (LRM 16.12.14), which see
  // the change at the next time step.
  Runtime& run = AsRuntime(current_runtime());
  if (abort_pending_ || Disabled() ||
      !run.CanSchedule(run.Now() + 1, support::Region::kPreActive)) {
    return;
  }
  abort_pending_ = true;
  run.ScheduleAtNextSlot(aborting_);
}

void PropertyEvaluation::Abort() {
  abort_pending_ = false;
  if (Disabled() || Answered()) {
    return;
  }
  attempts_.TestAborts();
  Settled();
}

void PropertyEvaluation::Settled() {
  // A disabled evaluation answers nothing, so nothing is evaluated again and
  // the process is never woken (LRM 16.12, 16.17).
  if (Disabled()) {
    pending_ticks_ = 0;
    stepping_.Unlink();
    testing_.Unlink();
    aborting_.Unlink();
    abort_pending_ = false;
    return;
  }
  if (Answered()) {
    effects_->WakeParkedOn(answers_);
  }
}

PropertyEvaluationAwaiter::PropertyEvaluationAwaiter(
    RuntimeEffects& effects, std::span<const Trigger* const> clock,
    std::span<const Trigger* const> read_between_ticks,
    std::span<const std::int64_t> program, const AssertionControl* control)
    : StateAwaiter(OnResuming::kKeepsPendingReports, 1),
      evaluation_(effects, clock, read_between_ticks, program, control) {
  EnrolOn(evaluation_.Answers());
}

PropertyEvaluationAwaiter::~PropertyEvaluationAwaiter() = default;

auto PropertyEvaluationAwaiter::Attempts() -> EvaluationAttempts* {
  return &evaluation_.Attempts();
}

void PropertyEvaluationAwaiter::Bind(EvaluationAttempt::Closure closure) {
  evaluation_.Bind(std::move(closure));
}

auto PropertyEvaluationAwaiter::Holds() const -> bool {
  return evaluation_.Answered();
}

auto WaitOnPropertyEvaluation(
    RuntimeEffects& effects, std::span<const Trigger> clock,
    std::span<const Trigger> read_between_ticks,
    std::span<const std::int64_t> program, const AssertionControl* control)
    -> PropertyEvaluationAwaiter {
  std::vector<const Trigger*> clock_leaves;
  for (const Trigger& trigger : clock) {
    clock_leaves.push_back(&trigger);
  }
  std::vector<const Trigger*> between_ticks_leaves;
  for (const Trigger& trigger : read_between_ticks) {
    between_ticks_leaves.push_back(&trigger);
  }
  return WaitOnPropertyEvaluation(
      effects, clock_leaves, between_ticks_leaves, program, control);
}

auto WaitOnPropertyEvaluation(
    RuntimeEffects& effects, std::span<const Trigger* const> clock,
    std::span<const Trigger* const> read_between_ticks,
    std::span<const std::int64_t> program, const AssertionControl* control)
    -> PropertyEvaluationAwaiter {
  return PropertyEvaluationAwaiter{
      effects, clock, read_between_ticks, program, control};
}

}  // namespace lyra::runtime

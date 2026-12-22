#include "lyra/runtime/property_wait.hpp"

#include <cstddef>
#include <cstdint>
#include <memory>
#include <new>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/function_ref.hpp"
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
    std::span<const std::int64_t> program, const AssertionControl* control,
    LocalContexts* contexts) {
  attempts_.Hold(program, control, contexts);
  stepping_.Bind([this] { Step(); });
  testing_.Bind([this] { Test(); });
  next_slot_.Bind([this] {
    next_slot_pending_ = false;
    stepping_.ArmNow(*effects_, support::Region::kObserved);
  });
}

void PropertyEvaluation::Begin(
    RuntimeEffects& effects, std::span<const Trigger> clocks,
    std::span<const std::int64_t> clock_of_leaf,
    std::span<const Trigger> read_between_ticks, Awaiter& waiting) {
  Arrange(
      effects, clocks.size() + read_between_ticks.size(), clock_of_leaf,
      waiting);
  for (const Trigger& trigger : clocks) {
    Watch(trigger);
  }
  for (const Trigger& trigger : read_between_ticks) {
    Watch(trigger);
  }
  Observe();
}

void PropertyEvaluation::Begin(
    RuntimeEffects& effects, std::span<const Trigger* const> clocks,
    std::span<const std::int64_t> clock_of_leaf,
    std::span<const Trigger* const> read_between_ticks, Awaiter& waiting) {
  Arrange(
      effects, clocks.size() + read_between_ticks.size(), clock_of_leaf,
      waiting);
  for (const Trigger* trigger : clocks) {
    Watch(*trigger);
  }
  for (const Trigger* trigger : read_between_ticks) {
    Watch(*trigger);
  }
  Observe();
}

void PropertyEvaluation::Arrange(
    RuntimeEffects& effects, std::size_t places,
    std::span<const std::int64_t> clock_of_leaf, Awaiter& waiting) {
  effects_ = &effects;
  waiting_ = &waiting;
  clock_of_.assign(clock_of_leaf.begin(), clock_of_leaf.end());
  // No membership is enrolled between reaches, so a block too small is
  // replaced; one large enough is kept.
  if (places > memberships_.size()) {
    memberships_ = std::vector<WaitMembership>(places);
  }
}

void PropertyEvaluation::Watch(const Trigger& trigger) {
  EnrolOnPlace(
      memberships_[watched_++], Observer(this), WritesTold::kEach, trigger);
}

void PropertyEvaluation::Observe() {
  // What a tick is measured from is what each clock expression is worth where
  // the evaluation begins (LRM 9.4.2), and so is a change of a part a
  // condition tested between ticks reads whose value its leaf compares (LRM
  // 16.12, 16.12.14).
  for (const WaitMembership& membership :
       std::span{memberships_}.first(watched_)) {
    ArmItsObservation(membership);
  }
}

void PropertyEvaluation::End() {
  // Each membership enrolled ends, which unlinks it, and a fresh one takes its
  // place, as a wait set to watch other places does: an enrolment states only
  // some of what a membership holds.
  for (std::size_t i = 0; i < watched_; ++i) {
    std::destroy_at(&memberships_[i]);
    std::construct_at(&memberships_[i]);
  }
  watched_ = 0;
  clock_of_.clear();
  stepping_.Unlink();
  testing_.Unlink();
  next_slot_.Unlink();
  next_slot_pending_ = false;
  attempts_.Release();
  waiting_ = nullptr;
  effects_ = nullptr;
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
  if (position < clock_of_.size()) {
    attempts_.Tick(clock_of_[position]);
    stepping_.ArmNow(*effects_, support::Region::kObserved);
    return;
  }
  testing_.ArmNow(*effects_, support::Region::kActive);
}

void PropertyEvaluation::Step() {
  if (Disabled() || Answered()) {
    return;
  }
  attempts_.Step();
  Settled();
  if (!Disabled() && !Answered() && attempts_.DueAtNextStep()) {
    StepAtNextSlot();
  }
}

void PropertyEvaluation::Test() {
  if (Disabled() || Answered()) {
    return;
  }
  attempts_.TestDisable();
  Settled();
  // An abort condition is read from sampled values (LRM 16.12.14), which see
  // the change at the next time step.
  if (!Disabled()) StepAtNextSlot();
}

void PropertyEvaluation::StepAtNextSlot() {
  Runtime& run = AsRuntime(current_runtime());
  if (next_slot_pending_ ||
      !run.CanSchedule(run.Now() + 1, support::Region::kPreActive)) {
    return;
  }
  next_slot_pending_ = true;
  run.ScheduleAtNextSlot(next_slot_);
}

void PropertyEvaluation::Settled() {
  // A disabled evaluation answers nothing, so nothing is evaluated again and
  // the process is never woken (LRM 16.12, 16.17).
  if (Disabled()) {
    stepping_.Unlink();
    testing_.Unlink();
    next_slot_.Unlink();
    next_slot_pending_ = false;
    return;
  }
  if (!Answered()) {
    return;
  }
  // The answer is an occurrence for the one process waiting on it, which
  // wakes it only where it is parked at its wait: one stopped from outside
  // asks again as it is started (LRM 9.7).
  Activation* const parked = waiting_->Parked();
  if (parked == nullptr) {
    return;
  }
  auto wake = [this, parked] { effects_->Wake(parked); };
  effects_->TellOneOccurrence(base::FunctionRef<void()>(wake));
}

auto PropertyEvaluationPool::Take(
    std::span<const std::int64_t> program, const AssertionControl* control,
    LocalContexts* contexts) -> std::unique_ptr<PropertyEvaluation> {
  if (free_.empty()) {
    return std::make_unique<PropertyEvaluation>(program, control, contexts);
  }
  std::unique_ptr<PropertyEvaluation> taken = std::move(free_.back());
  free_.pop_back();
  return taken;
}

void PropertyEvaluationPool::Give(
    std::unique_ptr<PropertyEvaluation> evaluation) {
  evaluation->End();
  free_.push_back(std::move(evaluation));
}

PropertyEvaluationAwaiter::~PropertyEvaluationAwaiter() {
  pool_->Give(std::move(evaluation_));
}

auto PropertyEvaluationAwaiter::Attempts() -> EvaluationAttempts* {
  return &evaluation_->Attempts();
}

auto PropertyEvaluationAwaiter::Allocate(
    std::size_t size, std::size_t alignment) -> void* {
  return evaluation_->Attempts().Allocate(size, alignment);
}

void PropertyEvaluationAwaiter::Bind(void* made) {
  evaluation_->Attempts().Commit(made);
}

void PropertyEvaluationAwaiter::Stop(Stopping& stopping) {
  if (evaluation_->Answered()) {
    stopping.CarriesOn();
  } else {
    stopping.UntilAnOccurrence();
  }
}

auto WaitOnPropertyEvaluation(
    RuntimeEffects& effects, std::span<const Trigger> clocks,
    std::span<const std::int64_t> clock_of_leaf,
    std::span<const Trigger> read_between_ticks, PropertyEvaluationPool* pool,
    std::span<const std::int64_t> program, const AssertionControl* control,
    LocalContexts* contexts) -> PropertyEvaluationAwaiter {
  return PropertyEvaluationAwaiter{
      effects, clocks,  clock_of_leaf, read_between_ticks,
      *pool,   program, control,       contexts};
}

auto WaitOnPropertyEvaluation(
    RuntimeEffects& effects, std::span<const Trigger* const> clocks,
    std::span<const std::int64_t> clock_of_leaf,
    std::span<const Trigger* const> read_between_ticks,
    PropertyEvaluationPool* pool, std::span<const std::int64_t> program,
    const AssertionControl* control, LocalContexts* contexts)
    -> PropertyEvaluationAwaiter {
  return PropertyEvaluationAwaiter{
      effects, clocks,  clock_of_leaf, read_between_ticks,
      *pool,   program, control,       contexts};
}

}  // namespace lyra::runtime

auto operator new(
    std::size_t size, lyra::runtime::PropertyEvaluationAwaiter* wait) -> void* {
  return wait->Allocate(size, __STDCPP_DEFAULT_NEW_ALIGNMENT__);
}

auto operator new(
    std::size_t size, std::align_val_t alignment,
    lyra::runtime::PropertyEvaluationAwaiter* wait) -> void* {
  return wait->Allocate(size, static_cast<std::size_t>(alignment));
}

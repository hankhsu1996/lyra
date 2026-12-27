#include "lyra/runtime/property_wait.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/function_ref.hpp"
#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/evaluation_table.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/region.hpp"

namespace lyra::runtime {

PropertyEvaluationAwaiter::PropertyEvaluationAwaiter(
    RuntimeEffects& effects, std::span<const Trigger> clocks,
    std::span<const std::int64_t> clock_of_leaf,
    std::span<const Trigger> read_between_ticks)
    : Awaiter(OnResuming::kKeepsPendingReports),
      effects_(&effects),
      memberships_(clocks.size() + read_between_ticks.size()),
      clock_of_(clock_of_leaf.begin(), clock_of_leaf.end()) {
  for (const std::uint64_t clock : clock_of_) {
    ticked_.resize(std::max<std::size_t>(ticked_.size(), clock + 1));
  }
  next_slot_.Bind([this] {
    next_slot_pending_ = false;
    stepping_.ArmNow(*effects_, support::Region::kObserved);
  });
  std::size_t watched = 0;
  const auto watch = [&](const Trigger& trigger) {
    EnrolOnPlace(
        memberships_[watched++], Observer(this), WritesTold::kEach, trigger);
  };
  for (const Trigger& trigger : clocks) watch(trigger);
  for (const Trigger& trigger : read_between_ticks) watch(trigger);
  // What a tick is measured from is what each clock expression is worth where
  // the evaluation begins (LRM 9.4.2), and so is a change of a part a
  // condition tested between ticks reads whose value its leaf compares (LRM
  // 16.12, 16.12.14).
  for (const WaitMembership& membership : memberships_) {
    ArmItsObservation(membership);
  }
}

auto PropertyEvaluationAwaiter::Table() -> EvaluationTable* {
  return &table_;
}

void PropertyEvaluationAwaiter::BindStep(OwnedCall step) {
  stepping_.Bind(std::move(step));
}

void PropertyEvaluationAwaiter::BindTest(OwnedCall test) {
  testing_.Bind(std::move(test));
}

auto PropertyEvaluationAwaiter::TakeTick(std::uint64_t clock) -> bool {
  const bool ticked = ticked_[clock];
  ticked_[clock] = false;
  return ticked;
}

void PropertyEvaluationAwaiter::Reached(const WaitMembership& membership) {
  if (failed_) return;
  bool is_event = false;
  auto decide = [&] { is_event = ReachingIsAnEvent(membership); };
  const std::expected<void, Unwound> decided =
      CatchUnwind(base::FunctionRef<void()>(decide));
  if (!decided.has_value()) {
    if (decided.error().control_effect) ResumeUnwind(decided.error());
    failed_ = true;
    StopStepping();
    ReportRaisedError(*effects_, decided.error().raised);
    return;
  }
  if (!is_event) return;
  if (const std::optional<std::uint64_t> clock = ClockHeardBy(membership)) {
    ticked_[*clock] = true;
    StepInThisSlot();
    return;
  }
  testing_.ArmNow(*effects_, support::Region::kActive);
}

auto PropertyEvaluationAwaiter::ClockHeardBy(
    const WaitMembership& membership) const -> std::optional<std::uint64_t> {
  for (std::size_t leaf = 0; leaf < clock_of_.size(); ++leaf) {
    if (&memberships_[leaf] == &membership) return clock_of_[leaf];
  }
  return std::nullopt;
}

void PropertyEvaluationAwaiter::Watch(AccessReport* report) {
  report->SettleAsReached();
  // A membership never moves while it is enrolled, so the ones before end and
  // as many as there are places now take their place.
  reached_by_test_.clear();
  reached_by_test_ = std::vector<WaitMembership>(
      report->Reached().size() + report->Expiries().size());
  std::size_t watched = 0;
  for (const Trigger& trigger : report->Reached()) {
    EnrolOnPlace(
        reached_by_test_[watched++], Observer(this), WritesTold::kEach,
        trigger);
  }
  for (IntrusiveHList<WaitMembership>* expiry : report->Expiries()) {
    WaitMembership& membership = reached_by_test_[watched++];
    membership.observer = Observer(this);
    expiry->PushBack(membership);
  }
  report->Clear();
}

void PropertyEvaluationAwaiter::StepInThisSlot() {
  stepping_.ArmNow(*effects_, support::Region::kObserved);
}

void PropertyEvaluationAwaiter::StepAtNextSlot() {
  Runtime& run = AsRuntime(current_runtime());
  if (next_slot_pending_ ||
      !run.CanSchedule(run.Now() + 1, support::Region::kPreActive)) {
    return;
  }
  next_slot_pending_ = true;
  run.ScheduleAtNextSlot(next_slot_);
}

void PropertyEvaluationAwaiter::Finish() {
  memberships_.clear();
  reached_by_test_.clear();
  StopStepping();
}

void PropertyEvaluationAwaiter::StopStepping() {
  stepping_.Unlink();
  testing_.Unlink();
  next_slot_.Unlink();
}

void PropertyEvaluationAwaiter::Answer() {
  answered_ = true;
  Finish();
  // The answer is an occurrence for the one process waiting on it, which
  // wakes it only where it is parked at its wait: one stopped from outside
  // asks again as it is started (LRM 9.7).
  Activation* const parked = Parked();
  if (parked == nullptr) return;
  auto wake = [this, parked] { effects_->Wake(parked); };
  effects_->TellOneOccurrence(base::FunctionRef<void()>(wake));
}

void PropertyEvaluationAwaiter::Abandon() {
  Finish();
}

void PropertyEvaluationAwaiter::Stop(Stopping& stopping) {
  if (answered_) {
    stopping.CarriesOn();
  } else {
    stopping.UntilAnOccurrence();
  }
}

auto WaitOnPropertyEvaluation(
    RuntimeEffects& effects, std::span<const Trigger> clocks,
    std::span<const std::int64_t> clock_of_leaf,
    std::span<const Trigger> read_between_ticks) -> PropertyEvaluationAwaiter {
  return PropertyEvaluationAwaiter{
      effects, clocks, clock_of_leaf, read_between_ticks};
}

}  // namespace lyra::runtime

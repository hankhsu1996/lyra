#include "lyra/runtime/value_change_wait.hpp"

#include <cstddef>
#include <span>
#include <utility>

#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/combinational_updates.hpp"

namespace lyra::runtime {

namespace {

// Takes what each of `watched` watches now as what later changes are measured
// from (LRM 9.4.2): where a wait begins, and again where a stopped execution
// waits afresh (LRM 9.7).
void ArmEach(std::span<const WaitMembership> watched) {
  for (const WaitMembership& membership : watched) {
    ArmItsObservation(membership);
  }
}

}  // namespace

void BeginStandingWait(
    std::span<const WaitMembership> watched, bool reached, Stopping& stopping) {
  if (reached) {
    ArmEach(watched);
  }
  stopping.UntilAnOccurrence();
}

void BeginPerIntervalWait(
    std::span<const WaitMembership> watched, bool reached, Stopping& stopping) {
  current_runtime().EndInterval();
  BeginStandingWait(watched, reached, stopping);
}

void SuspendPerIntervalWait() {
  current_runtime().EndInterval();
}

void BeginContinuousWait(
    std::span<const WaitMembership> watched, bool reached, Stopping& stopping) {
  ArmEach(watched);
  if (reached) {
    stopping.LaterInThisTimeStep(RegionInSet::kActive);
  } else {
    stopping.UntilAnOccurrence();
  }
}

StandingAwaiter::StandingAwaiter(std::span<const Trigger> triggers)
    : StandingAwaiter(triggers, WritesTold::kEach) {
}

StandingAwaiter::StandingAwaiter(std::span<const Trigger* const> triggers)
    : WatchingAwaiter(OnResuming::kFlushesPendingReports, triggers.size()) {
  for (const Trigger* trigger : triggers) {
    EnrolOnLeaf(*trigger);
  }
}

StandingAwaiter::StandingAwaiter(
    std::span<const Trigger> triggers, WritesTold told)
    : WatchingAwaiter(OnResuming::kFlushesPendingReports, triggers.size()) {
  for (const Trigger& trigger : triggers) {
    EnrolOnLeaf(trigger, told);
  }
}

StandingAwaiter::~StandingAwaiter() = default;

auto StandingAwaiter::TakeReached(const Stopping& stopping) -> bool {
  return std::exchange(reached_while_not_waiting_, false) ||
         stopping.WasReached();
}

void StandingAwaiter::Stop(Stopping& stopping) {
  BeginStandingWait(Enrolled(), TakeReached(stopping), stopping);
}

// Whatever moved while the process was stopped is not an occurrence this wait
// may report (LRM 9.7), so it begins again, each observation measuring from
// what its expression is worth now.
void StandingAwaiter::StopAgain(Stopping& stopping) {
  reached_while_not_waiting_ = true;
  Stop(stopping);
}

void StandingAwaiter::ReachedWhileNotWaiting() {
  reached_while_not_waiting_ = true;
}

PerIntervalAwaiter::PerIntervalAwaiter(std::span<const Trigger> triggers)
    : StandingAwaiter(triggers, WritesTold::kNetChangePerInterval) {
}

PerIntervalAwaiter::~PerIntervalAwaiter() = default;

void PerIntervalAwaiter::Stop(Stopping& stopping) {
  BeginPerIntervalWait(Enrolled(), TakeReached(stopping), stopping);
}

void PerIntervalAwaiter::Suspending() {
  SuspendPerIntervalWait();
}

ContinuousAwaiter::ContinuousAwaiter(
    ProcessExecution& waiting, std::span<const Trigger> triggers)
    : WatchingAwaiter(OnResuming::kKeepsPendingReports, triggers.size()),
      waiting_(&waiting) {
  for (const Trigger& trigger : triggers) {
    EnrolOnLeaf(trigger);
  }
}

ContinuousAwaiter::ContinuousAwaiter(
    ProcessExecution& waiting, std::span<const Trigger* const> triggers)
    : WatchingAwaiter(OnResuming::kKeepsPendingReports, triggers.size()),
      waiting_(&waiting) {
  for (const Trigger* trigger : triggers) {
    EnrolOnLeaf(*trigger);
  }
}

ContinuousAwaiter::~ContinuousAwaiter() = default;

void ContinuousAwaiter::Stop(Stopping& stopping) {
  BeginContinuousWait(
      Enrolled(),
      std::exchange(reached_while_executing_, false) ||
          stopping.WasReachedWhileExecuting(),
      stopping);
}

// A change made while the process executes may follow the evaluation's
// reading whoever makes it, since what its update sets off at the occurrence
// runs inside that execution (LRM 4.9.1, 19.3).
void ContinuousAwaiter::ReachedWhileNotWaiting() {
  if (waiting_->IsExecuting()) {
    reached_while_executing_ = true;
  }
}

auto ContinuousAwaiter::RunsAgainOnAChangeItMakes() const -> bool {
  return true;
}

ReachedPlacesAwaiter::ReachedPlacesAwaiter()
    : WatchingAwaiter(OnResuming::kFlushesPendingReports, 0) {
}

ReachedPlacesAwaiter::~ReachedPlacesAwaiter() = default;

void ReachedPlacesAwaiter::Stop(Stopping& stopping) {
  stopping.UntilAnOccurrence();
}

void ReachedPlacesAwaiter::WatchReached(
    std::span<AccessReport* const> reports) {
  std::size_t places = 0;
  for (AccessReport* report : reports) {
    report->SettleAsReached();
    places += report->Reached().size() + report->Expiries().size();
  }
  WatchAfresh(places);
  for (AccessReport* report : reports) {
    for (const Trigger& trigger : report->Reached()) {
      EnrolOnLeaf(trigger);
    }
    for (IntrusiveHList<WaitMembership>* expiry : report->Expiries()) {
      EnrolOn(*expiry);
    }
    report->Clear();
  }
}

LevelConditionAwaiter::LevelConditionAwaiter() = default;

LevelConditionAwaiter::~LevelConditionAwaiter() = default;

void LevelConditionAwaiter::Watch(std::span<AccessReport* const> reports) {
  WatchReached(reports);
}

void LevelConditionAwaiter::StopAgain(Stopping& stopping) {
  stopping.CarriesOn();
}

RecollectingEventAwaiter::RecollectingEventAwaiter() = default;

RecollectingEventAwaiter::~RecollectingEventAwaiter() = default;

void RecollectingEventAwaiter::Watch(
    std::span<AccessReport* const> reports,
    std::span<const Observation* const> observations) {
  WatchReached(reports);
  observations_.clear();
  for (const Observation* observation : observations) {
    observations_.push_back(*observation);
  }
}

void RecollectingEventAwaiter::StopAgain(Stopping& stopping) {
  for (const Observation& observation : observations_) {
    observation.Disarm();
  }
  stopping.CarriesOn();
}

auto WaitOn(std::span<const Trigger> triggers) -> StandingAwaiter {
  return StandingAwaiter{triggers};
}

auto WaitOn(std::span<const Trigger* const> triggers) -> StandingAwaiter {
  return StandingAwaiter{triggers};
}

// Each wait is made where the procedure begins, before it first runs, by the
// thread the procedure runs as, which from then on runs combinational logic
// in the dialect the wait states.
auto WaitPerChangeOnImplicitList(const AccessReport* report)
    -> StandingAwaiter {
  current_runtime().RunningThread().SetCombinationalUpdates(
      support::CombinationalUpdates::kPerChange);
  return StandingAwaiter{report->ImplicitList()};
}

auto WaitPerIntervalOnImplicitList(const AccessReport* report)
    -> PerIntervalAwaiter {
  current_runtime().RunningThread().SetCombinationalUpdates(
      support::CombinationalUpdates::kPerInterval);
  return PerIntervalAwaiter{report->ImplicitList()};
}

auto WaitContinuouslyOn(std::span<const Trigger> triggers)
    -> ContinuousAwaiter {
  return ContinuousAwaiter{current_runtime().RunningThread(), triggers};
}

auto WaitContinuouslyOn(std::span<const Trigger* const> triggers)
    -> ContinuousAwaiter {
  return ContinuousAwaiter{current_runtime().RunningThread(), triggers};
}

auto WaitRecollecting() -> RecollectingEventAwaiter {
  return RecollectingEventAwaiter{};
}

auto WaitUntil() -> LevelConditionAwaiter {
  return LevelConditionAwaiter{};
}

}  // namespace lyra::runtime

#include "lyra/runtime/value_change_wait.hpp"

#include <cstddef>
#include <span>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/read_report.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/combinational_updates.hpp"

namespace lyra::runtime {

namespace {

// What an occurrence on `standing`, a wait `waiting` builds to stand for its
// whole life, tells: the reaction where it is told directly, as itself or as a
// member of its group, and otherwise the wait, which wakes the frame parked on
// it.
auto ObserverOf(WatchingAwaiter& standing, Runner& waiting) -> Observer {
  if (Reaction* reaction = waiting.ToldDirectly()) {
    return reaction->AsObserver();
  }
  return &standing;
}

// The execution building a wait that stands for its whole life, which is what
// waits on it.
auto WaitingExecution() -> Runner& {
  Runner* const running = current_runtime().RunningExecution();
  if (running == nullptr) {
    throw InternalError(
        "WaitingExecution: a wait is built only by what runs, and nothing "
        "runs -- please report this as a bug");
  }
  return *running;
}

}  // namespace

StandingAwaiter::StandingAwaiter(
    Runner& waiting, std::span<const Trigger> triggers)
    : StandingAwaiter(waiting, triggers, WritesTold::kEach) {
}

StandingAwaiter::StandingAwaiter(
    Runner& waiting, std::span<const Trigger* const> triggers)
    : WatchingAwaiter(OnResuming::kFlushesPendingReports, triggers.size()) {
  const Observer observer = ObserverOf(*this, waiting);
  for (const Trigger* trigger : triggers) {
    EnrolOnLeafAs(observer, WritesTold::kEach, *trigger);
  }
}

StandingAwaiter::StandingAwaiter(
    Runner& waiting, std::span<const Trigger> triggers, WritesTold told)
    : WatchingAwaiter(OnResuming::kFlushesPendingReports, triggers.size()) {
  const Observer observer = ObserverOf(*this, waiting);
  for (const Trigger& trigger : triggers) {
    EnrolOnLeafAs(observer, told, trigger);
  }
}

StandingAwaiter::~StandingAwaiter() = default;

// What a change is measured from is what the expression was worth where the
// wait begins (LRM 9.4.2). Each occurrence that reaches the wait while the
// execution waits here moves that baseline as it is asked, so it is already
// current unless something reached the wait while it did not.
void StandingAwaiter::Stop(Stopping& stopping) {
  if (reached_while_not_waiting_ || stopping.WasReached()) {
    ArmObservations();
    reached_while_not_waiting_ = false;
  }
  stopping.UntilAnOccurrence();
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

PerIntervalAwaiter::PerIntervalAwaiter(
    Runner& waiting, std::span<const Trigger> triggers)
    : StandingAwaiter(waiting, triggers, WritesTold::kNetChangePerInterval) {
}

PerIntervalAwaiter::~PerIntervalAwaiter() = default;

// It begins as the procedure's own execution ends, whose writes are no event
// for it (LRM 9.4.2), and as it is started again, which waits afresh (LRM 9.7):
// either way the interval under way ends first.
void PerIntervalAwaiter::Stop(Stopping& stopping) {
  current_runtime().EndInterval();
  StandingAwaiter::Stop(stopping);
}

void PerIntervalAwaiter::Suspending() {
  current_runtime().EndInterval();
}

ContinuousAwaiter::ContinuousAwaiter(
    ProcessExecution& waiting, std::span<const Trigger> triggers)
    : WatchingAwaiter(OnResuming::kKeepsPendingReports, triggers.size()),
      waiting_(&waiting) {
  const Observer told = ObserverOf(*this, waiting);
  for (const Trigger& trigger : triggers) {
    EnrolOnLeafAs(told, WritesTold::kEach, trigger);
  }
}

ContinuousAwaiter::ContinuousAwaiter(
    ProcessExecution& waiting, std::span<const Trigger* const> triggers)
    : WatchingAwaiter(OnResuming::kKeepsPendingReports, triggers.size()),
      waiting_(&waiting) {
  const Observer told = ObserverOf(*this, waiting);
  for (const Trigger* trigger : triggers) {
    EnrolOnLeafAs(told, WritesTold::kEach, *trigger);
  }
}

ContinuousAwaiter::~ContinuousAwaiter() = default;

// A part whose value its leaf compares is measured from what the evaluation
// just made read.
void ContinuousAwaiter::Stop(Stopping& stopping) {
  ArmObservations();
  if (reached_while_executing_ || stopping.WasReachedWhileExecuting()) {
    reached_while_executing_ = false;
    stopping.LaterInThisTimeStep(RegionInSet::kActive);
  } else {
    stopping.UntilAnOccurrence();
  }
}

// A change made while the process executes may follow the evaluation's
// reading whoever makes it, since what its update sets off at the occurrence
// runs inside that execution (LRM 4.9.1, 19.3).
void ContinuousAwaiter::ReachedWhileNotWaiting() {
  if (waiting_->IsExecuting()) {
    reached_while_executing_ = true;
  }
}

ReachedPlacesAwaiter::ReachedPlacesAwaiter()
    : WatchingAwaiter(OnResuming::kFlushesPendingReports, 0) {
}

ReachedPlacesAwaiter::~ReachedPlacesAwaiter() = default;

void ReachedPlacesAwaiter::Stop(Stopping& stopping) {
  stopping.UntilAnOccurrence();
}

void ReachedPlacesAwaiter::WatchReached(std::span<ReadReport* const> reports) {
  std::size_t places = 0;
  for (ReadReport* report : reports) {
    report->SettleAsReached();
    places += report->Reached().size() + report->Expiries().size();
  }
  WatchAfresh(places);
  for (ReadReport* report : reports) {
    for (const Trigger& trigger : report->Reached()) {
      EnrolOnLeaf(trigger);
    }
    for (IntrusiveList<WaitMembership>* expiry : report->Expiries()) {
      EnrolOn(*expiry);
    }
    report->Clear();
  }
}

LevelConditionAwaiter::LevelConditionAwaiter() = default;

LevelConditionAwaiter::~LevelConditionAwaiter() = default;

void LevelConditionAwaiter::Watch(std::span<ReadReport* const> reports) {
  WatchReached(reports);
}

void LevelConditionAwaiter::StopAgain(Stopping& stopping) {
  stopping.CarriesOn();
}

RecollectingEventAwaiter::RecollectingEventAwaiter() = default;

RecollectingEventAwaiter::~RecollectingEventAwaiter() = default;

void RecollectingEventAwaiter::Watch(
    std::span<ReadReport* const> reports,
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
  return StandingAwaiter{WaitingExecution(), triggers};
}

auto WaitOn(std::span<const Trigger* const> triggers) -> StandingAwaiter {
  return StandingAwaiter{WaitingExecution(), triggers};
}

// Each wait is made where the procedure begins, before it first runs, by the
// process the procedure runs as, which from then on runs combinational logic
// in the dialect the wait states.
auto WaitPerChangeOnImplicitList(const ReadReport* report) -> StandingAwaiter {
  ProcessExecution& execution = current_runtime().RunningProcessExecution();
  execution.SetCombinationalUpdates(support::CombinationalUpdates::kPerChange);
  return StandingAwaiter{execution, report->ImplicitList()};
}

auto WaitPerIntervalOnImplicitList(const ReadReport* report)
    -> PerIntervalAwaiter {
  ProcessExecution& execution = current_runtime().RunningProcessExecution();
  execution.SetCombinationalUpdates(
      support::CombinationalUpdates::kPerInterval);
  return PerIntervalAwaiter{execution, report->ImplicitList()};
}

auto WaitContinuouslyOn(std::span<const Trigger> triggers)
    -> ContinuousAwaiter {
  return ContinuousAwaiter{
      current_runtime().RunningProcessExecution(), triggers};
}

auto WaitContinuouslyOn(std::span<const Trigger* const> triggers)
    -> ContinuousAwaiter {
  return ContinuousAwaiter{
      current_runtime().RunningProcessExecution(), triggers};
}

auto WaitRecollecting() -> RecollectingEventAwaiter {
  return RecollectingEventAwaiter{};
}

auto WaitUntil() -> LevelConditionAwaiter {
  return LevelConditionAwaiter{};
}

}  // namespace lyra::runtime

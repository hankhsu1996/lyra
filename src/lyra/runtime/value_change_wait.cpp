#include "lyra/runtime/value_change_wait.hpp"

#include <iterator>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/read_report.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

namespace {

// What an occurrence on `standing`, a wait `waiting` builds to stand for its
// whole life, tells: the reaction where it is told directly, and otherwise the
// wait, which wakes the frame parked on it.
auto ObserverOf(WatchingAwaiter& standing, Runner& waiting) -> Observer {
  if (Reaction* reaction = waiting.ToldDirectly()) {
    return reaction;
  }
  return &standing;
}

// A wait on storage that stays the same for as long as the body holding it
// runs: an event control a change decides (LRM 9.4.2), `@*` among them (LRM
// 9.4.2.2), and the wait of an `always_comb` or `always_latch` on its implicit
// list (LRM 9.2.2.2.1), which models combinational or latched logic and is
// triggered when what it reads changes (LRM 9.2.2.2, 9.2.2.3). It enrols on
// each place once, where it is built, and a stop says only that the execution
// waits here now. As an implicit list's wait it is the per-change observer, in
// a design built as the standard reads: told each change of what the procedure
// reads (LRM 4.3, 4.5).
class StandingAwaiter : public WatchingAwaiter {
 public:
  StandingAwaiter(Runner& waiting, std::span<const Trigger> triggers)
      : StandingAwaiter(waiting, triggers, WritesTold::kEach) {
  }

  // Resuming from it is a violation report flush point (LRM 12.4.2.1).
  StandingAwaiter(Runner& waiting, std::span<const Trigger* const> triggers)
      : WatchingAwaiter(OnResuming::kFlushesPendingReports, triggers.size()) {
    const Observer observer = ObserverOf(*this, waiting);
    for (const Trigger* trigger : triggers) {
      EnrolOnLeafAs(observer, WritesTold::kEach, *trigger);
    }
  }

  // What a change is measured from is what the expression was worth where the
  // wait begins (LRM 9.4.2). Each occurrence that reaches the wait while the
  // execution waits here moves that baseline as it is asked, so it is already
  // current unless something reached the wait while it did not.
  void Stop(Stopping& stopping) override {
    if (reached_while_not_waiting_) {
      ArmObservations();
      reached_while_not_waiting_ = false;
    }
    stopping.UntilAnOccurrence();
  }

  // Whatever moved while the process was stopped is not an occurrence this wait
  // may report (LRM 9.7), so it begins again, each observation measuring from
  // what its expression is worth now.
  void StopAgain(Stopping& stopping) override {
    reached_while_not_waiting_ = true;
    Stop(stopping);
  }

 protected:
  // Told of the writes of each place as `told` says.
  StandingAwaiter(
      Runner& waiting, std::span<const Trigger> triggers, WritesTold told)
      : WatchingAwaiter(OnResuming::kFlushesPendingReports, triggers.size()) {
    const Observer observer = ObserverOf(*this, waiting);
    for (const Trigger& trigger : triggers) {
      EnrolOnLeafAs(observer, told, trigger);
    }
  }

 private:
  void ReachedWhileNotWaiting() override {
    reached_while_not_waiting_ = true;
  }

  // Nothing has measured a baseline before the first stop, which is the same
  // as something having moved since the last one.
  bool reached_while_not_waiting_ = true;
};

// The per-interval observer, in a design built to coalesce combinational
// updates. A procedure writing a default and then a value changes what it
// writes twice in one execution, and each change is an event (LRM 4.3, 4.5),
// so two such procedures each reading the other's default wake each other for
// ever in a schedule running each to its stop. This observer is told instead
// the net change over an interval -- one execution of another such procedure
// -- of what it reads, and a write no interval accumulated as it lands.
//
// An interval's originals are shared by every observer listening while it
// runs, so the interval ends, telling each the net change so far, whenever one
// of them begins or stops listening; a new one then begins. An observer is
// thereby never told what changed before it listened, at the cost of an extra
// wake for the others where an interval is cut short.
class PerIntervalAwaiter final : public StandingAwaiter {
 public:
  PerIntervalAwaiter(Runner& waiting, std::span<const Trigger> triggers)
      : StandingAwaiter(waiting, triggers, WritesTold::kNetChangePerInterval) {
  }

  // It begins as the procedure's own execution ends, whose writes are no event
  // for it (LRM 9.4.2), and as it is started again, which waits afresh (LRM
  // 9.7): either way the interval under way ends first.
  void Stop(Stopping& stopping) override {
    current_runtime().EndInterval();
    StandingAwaiter::Stop(stopping);
  }

  void Suspending() override {
    current_runtime().EndInterval();
  }
};

// The sensitivity of a continuous process -- a continuous assignment, or a
// procedural one (LRM 4.9.1, 4.9.2) -- to the source elements of its
// expression. Its new value is an update of its own, and an update schedules an
// evaluation of every process sensitive to what it changed (LRM 4.5), this one
// included where its expression reads its own target. The process writes while
// it runs, so the change reaches this wait while the process does not wait
// here; it is kept, and the stop that follows schedules the evaluation it calls
// for. Only a change the process makes itself is one that follows its reading:
// one made while it waits in a queue to run comes before the evaluation that
// run makes, and that evaluation reads it. Where the process keeps changing
// what it reads, the time slot keeps going round its regions, and its bound on
// that is what ends the run.
class ContinuousAwaiter final : public WatchingAwaiter {
 public:
  // `waiting` is the execution that waits on it, which builds it before its
  // first evaluation. A flush point is a procedure's or a process's resumption
  // from an event control or a wait statement (LRM 12.4.2.1, 16.4.2); a
  // continuous process is no procedure and stops at neither.
  ContinuousAwaiter(Runner& waiting, std::span<const Trigger> triggers)
      : WatchingAwaiter(OnResuming::kKeepsPendingReports, triggers.size()),
        waiting_(&waiting) {
    const Observer told = ObserverOf(*this, waiting);
    for (const Trigger& trigger : triggers) {
      EnrolOnLeafAs(told, WritesTold::kEach, trigger);
    }
  }

  ContinuousAwaiter(Runner& waiting, std::span<const Trigger* const> triggers)
      : WatchingAwaiter(OnResuming::kKeepsPendingReports, triggers.size()),
        waiting_(&waiting) {
    const Observer told = ObserverOf(*this, waiting);
    for (const Trigger* trigger : triggers) {
      EnrolOnLeafAs(told, WritesTold::kEach, *trigger);
    }
  }

  // A part whose value its leaf compares is measured from what the evaluation
  // just made read.
  void Stop(Stopping& stopping) override {
    ArmObservations();
    if (changed_while_running_) {
      changed_while_running_ = false;
      stopping.LaterInThisTimeStep(RegionInSet::kActive);
    } else {
      stopping.UntilAnOccurrence();
    }
  }

 private:
  void ReachedWhileNotWaiting() override {
    if (current_runtime().RunningExecution() == waiting_) {
      changed_while_running_ = true;
    }
  }

  const Runner* waiting_;
  bool changed_while_running_ = false;
};

// Waiting for one of the places an evaluation the process made reached to
// report an occurrence, or for an object a weak reference answered to expire.
// What it watches is known only once the process has evaluated, so it is built
// at the stop, on what that evaluation reached; each construct built on it says
// for itself what starting a stopped process again asks (LRM 9.7). It holds
// nothing it watches, so what the evaluation held is let go once it has
// enrolled: an expiry that follows is told only once the process has stopped
// here, after the execution hands control back.
class ReachedPlacesAwaiter : public WatchingAwaiter {
 public:
  // The construct behind this wait is an event control its process decides or
  // a `wait` condition, each of which LRM 12.4.2.1 names as a violation report
  // flush point when it resumes the process.
  explicit ReachedPlacesAwaiter(ReachedPlaces reached)
      : WatchingAwaiter(
            OnResuming::kFlushesPendingReports,
            reached.triggers.size() + reached.expiries.size()) {
    for (const Trigger& trigger : reached.triggers) {
      EnrolOnLeaf(trigger);
    }
    for (IntrusiveList<WaitMembership>* expiry : reached.expiries) {
      EnrolOn(*expiry);
    }
  }

  void Stop(Stopping& stopping) override {
    stopping.UntilAnOccurrence();
  }
};

// Waiting for a condition the body itself tests (LRM 9.4.3). It watches the
// same leaves, because a change to what the condition reads is the only thing
// that can make it true -- but what it waits for is a state rather than an
// occurrence, and the only thing able to read that state is the body. So
// starting again after the process was stopped answers that it carries on and
// lets the body's own loop decide, which is exactly the evaluation LRM 9.7
// calls for: "resensitize the process ... to wait for the wait condition to
// become true. If the wait condition is now true ... the process is scheduled
// into the Active or Reactive region to continue its execution in the current
// time step."
class LevelConditionAwaiter final : public ReachedPlacesAwaiter {
 public:
  using ReachedPlacesAwaiter::ReachedPlacesAwaiter;

  void StopAgain(Stopping& stopping) override {
    stopping.CarriesOn();
  }
};

// Waiting for an event control its process decides: every place the last
// evaluation reached wakes it, and the process evaluates again to learn whether
// that was an event and what the expression reaches now (LRM 4.5, 9.4.2).
// Starting again after the process was stopped measures from what the
// expression is worth then, not from what it was worth before (LRM 9.7); that
// is an evaluation, so it is left to the process, which arms the observations
// on its next one.
class RecollectingEventAwaiter final : public ReachedPlacesAwaiter {
 public:
  RecollectingEventAwaiter(
      ReachedPlaces reached, std::span<const Observation* const> observations)
      : ReachedPlacesAwaiter(std::move(reached)) {
    observations_.reserve(observations.size());
    for (const Observation* observation : observations) {
      observations_.push_back(*observation);
    }
  }

  void StopAgain(Stopping& stopping) override {
    for (const Observation& observation : observations_) {
      observation.Disarm();
    }
    stopping.CarriesOn();
  }

 private:
  std::vector<Observation> observations_;
};

// Everything the reports collected, one wait's worth, leaving each report empty
// for the evaluation after.
auto Collected(std::span<ReadReport* const> reports) -> ReachedPlaces {
  ReachedPlaces collected;
  for (ReadReport* report : reports) {
    ReachedPlaces reached = report->TakeReached();
    collected.triggers.insert(
        collected.triggers.end(),
        std::make_move_iterator(reached.triggers.begin()),
        std::make_move_iterator(reached.triggers.end()));
    collected.expiries.insert(
        collected.expiries.end(), reached.expiries.begin(),
        reached.expiries.end());
    collected.held.insert(
        collected.held.end(), std::make_move_iterator(reached.held.begin()),
        std::make_move_iterator(reached.held.end()));
  }
  return collected;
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

auto WaitOn(std::span<const Trigger> triggers) -> Wait {
  return MakeWait<StandingAwaiter>(WaitingExecution(), triggers);
}

auto WaitOn(std::span<const Trigger* const> triggers) -> Wait {
  return MakeWait<StandingAwaiter>(WaitingExecution(), triggers);
}

// Each wait is made where the procedure begins, before it first runs, by the
// process the procedure runs as, which from then on runs combinational logic
// in the dialect the wait states.
auto WaitPerChangeOnImplicitList(const ReadReport* report) -> Wait {
  current_runtime().SetRunningCombinationalUpdates(
      support::CombinationalUpdates::kPerChange);
  return MakeWait<StandingAwaiter>(WaitingExecution(), report->ImplicitList());
}

auto WaitPerIntervalOnImplicitList(const ReadReport* report) -> Wait {
  current_runtime().SetRunningCombinationalUpdates(
      support::CombinationalUpdates::kPerInterval);
  return MakeWait<PerIntervalAwaiter>(
      WaitingExecution(), report->ImplicitList());
}

auto WaitContinuouslyOn(std::span<const Trigger> triggers) -> Wait {
  return MakeWait<ContinuousAwaiter>(WaitingExecution(), triggers);
}

auto WaitContinuouslyOn(std::span<const Trigger* const> triggers) -> Wait {
  return MakeWait<ContinuousAwaiter>(WaitingExecution(), triggers);
}

auto WaitRecollecting(
    std::span<ReadReport* const> reports,
    std::span<const Observation* const> observations) -> Wait {
  return MakeWait<RecollectingEventAwaiter>(Collected(reports), observations);
}

auto WaitUntil(std::span<ReadReport* const> reports) -> Wait {
  return MakeWait<LevelConditionAwaiter>(Collected(reports));
}

}  // namespace lyra::runtime

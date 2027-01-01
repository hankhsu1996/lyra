#pragma once

#include <span>
#include <vector>

#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

class ProcessExecution;

// The waits woken by what happens on storage: an event control (LRM 9.4.2,
// 15.5.2), an implicit sensitivity (LRM 9.2.2.2.1, 9.4.2.2), a `wait`
// statement (LRM 9.4.3), and the sensitivity of a continuous process (LRM
// 4.9.1, 4.9.2). They part company in five places: what they watch is fixed
// where the wait is built or known only once the process has evaluated,
// whether a change made while the process executes is an occurrence for it,
// whether each write is one or only the net change an interval leaves, whether
// resuming from them is a report flush point (LRM 12.4.2.1, 16.4.2), and what
// starting a stopped process again asks of them (LRM 9.7).
//
// What each of the waits fixed where they are built does as it begins is
// stated once below, whatever holds the memberships it is enrolled with: a
// frame's awaiter, or a static process told directly, which holds them
// itself.

// A wait on storage that stands for the body's whole life begins (LRM 9.4.2):
// what each change is measured from is what the expression was worth where it
// begins, and each occurrence that reaches it while the execution waits there
// moves that baseline as it is asked, so it is already current unless
// something reached the wait while the execution did not wait, `reached`. The
// execution waits for an occurrence.
void BeginStandingWait(
    std::span<const WaitMembership> watched, bool reached, Stopping& stopping);

// The same, told per interval: it begins as the procedure's own execution
// ends, whose writes are no event for it (LRM 9.4.2), and as it is started
// again, which waits afresh (LRM 9.7), so either way the interval under way
// ends first.
void BeginPerIntervalWait(
    std::span<const WaitMembership> watched, bool reached, Stopping& stopping);

// The same wait stops listening, its execution stopped from outside (LRM 9.7),
// which ends the interval under way as beginning does.
void SuspendPerIntervalWait();

// The sensitivity of a continuous process begins (LRM 4.9.1): a part whose
// value its leaf compares is measured from what the evaluation just made read,
// and a change that reached it while the process executed, `reached`, may have
// followed that reading, so the process is evaluated again in this time step
// rather than waiting.
void BeginContinuousWait(
    std::span<const WaitMembership> watched, bool reached, Stopping& stopping);

// A wait on storage that stays the same for as long as the body holding it
// runs: an event control a change decides (LRM 9.4.2), `@*` among them (LRM
// 9.4.2.2), and the wait of an `always_comb` or `always_latch` on its implicit
// list (LRM 9.2.2.2.1), which models combinational or latched logic and is
// triggered when what it reads changes (LRM 9.2.2.2, 9.2.2.3). It enrols on
// each place once, where it is built, and a stop says only that the execution
// waits here now. As an implicit list's wait it is the per-change observer, in
// a design built as the standard reads: told each change of what the procedure
// reads (LRM 4.3, 4.5). Resuming from it is a violation report flush point
// (LRM 12.4.2.1).
class StandingAwaiter : public WatchingAwaiter {
 public:
  explicit StandingAwaiter(std::span<const Trigger> triggers);
  StandingAwaiter(const StandingAwaiter&) = delete;
  auto operator=(const StandingAwaiter&) -> StandingAwaiter& = delete;
  StandingAwaiter(StandingAwaiter&&) = delete;
  auto operator=(StandingAwaiter&&) -> StandingAwaiter& = delete;
  ~StandingAwaiter() override;

  void Stop(Stopping& stopping) override;
  void StopAgain(Stopping& stopping) override;

 protected:
  // Told of the writes of each place as `told` says.
  StandingAwaiter(std::span<const Trigger> triggers, WritesTold told);

  // Whether anything reached it since it last began, `stopping` included,
  // which it begins again from now.
  [[nodiscard]] auto TakeReached(const Stopping& stopping) -> bool;

 private:
  void ReachedWhileNotWaiting() override;

  // Nothing has measured a baseline before the first stop, which is the same
  // as something having moved since the last one.
  bool reached_while_not_waiting_ = true;
};

// Waiting for a condition the body itself tests (LRM 9.4.3), where everything
// the condition reads stays the same storage for as long as the body holding
// the wait runs. A change to what the condition reads is the only thing that
// can make it true, but what it waits for is a state rather than an
// occurrence, and the only thing able to read that state is the body. So
// starting again after the process was stopped answers that it carries on and
// lets the body's own loop decide, which is exactly the evaluation LRM 9.7
// calls for: "resensitize the process ... to wait for the wait condition to
// become true. If the wait condition is now true ... the process is scheduled
// into the Active or Reactive region to continue its execution in the current
// time step."
class StandingConditionAwaiter final : public StandingAwaiter {
 public:
  explicit StandingConditionAwaiter(std::span<const Trigger> triggers);
  StandingConditionAwaiter(const StandingConditionAwaiter&) = delete;
  auto operator=(const StandingConditionAwaiter&)
      -> StandingConditionAwaiter& = delete;
  StandingConditionAwaiter(StandingConditionAwaiter&&) = delete;
  auto operator=(StandingConditionAwaiter&&)
      -> StandingConditionAwaiter& = delete;
  ~StandingConditionAwaiter() override;

  void StopAgain(Stopping& stopping) override;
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
  explicit PerIntervalAwaiter(std::span<const Trigger> triggers);
  PerIntervalAwaiter(const PerIntervalAwaiter&) = delete;
  auto operator=(const PerIntervalAwaiter&) -> PerIntervalAwaiter& = delete;
  PerIntervalAwaiter(PerIntervalAwaiter&&) = delete;
  auto operator=(PerIntervalAwaiter&&) -> PerIntervalAwaiter& = delete;
  ~PerIntervalAwaiter() override;

  void Stop(Stopping& stopping) override;
  void Suspending() override;
};

// The sensitivity of a continuous process -- a continuous assignment, or a
// procedural one (LRM 4.9.1, 4.9.2) -- to the source elements of its
// expression. Its new value is an update of its own, and an update schedules an
// evaluation of every process sensitive to what it changed (LRM 4.5), this one
// included where its expression reads its own target. The process writes while
// it executes, so the change reaches this wait while the process does not wait
// here; it is kept, and the stop that follows schedules the evaluation it calls
// for. Any change made while the process executes may follow its reading,
// whoever makes it -- its own update, or what that update sets off at the
// occurrence, which runs inside the execution -- while one made while it waits
// in a queue to run comes before the evaluation that run makes, and that
// evaluation reads it. Where the process keeps changing what it reads, the
// time slot never empties, and the limit on a slot's events is what ends the
// run. A flush point is a procedure's or a process's resumption from an
// event control or a wait statement (LRM 12.4.2.1, 16.4.2); a continuous
// process is no procedure and stops at neither.
class ContinuousAwaiter final : public WatchingAwaiter {
 public:
  // `waiting` is the execution that waits on it, which builds it before its
  // first evaluation.
  ContinuousAwaiter(
      ProcessExecution& waiting, std::span<const Trigger> triggers);
  ContinuousAwaiter(const ContinuousAwaiter&) = delete;
  auto operator=(const ContinuousAwaiter&) -> ContinuousAwaiter& = delete;
  ContinuousAwaiter(ContinuousAwaiter&&) = delete;
  auto operator=(ContinuousAwaiter&&) -> ContinuousAwaiter& = delete;
  ~ContinuousAwaiter() override;

  void Stop(Stopping& stopping) override;

  [[nodiscard]] auto RunsAgainOnAChangeItMakes() const -> bool override;

 private:
  void ReachedWhileNotWaiting() override;

  const ProcessExecution* waiting_;
  bool reached_while_executing_ = false;
};

// Waiting for one of the places an evaluation the process made reached to
// report an occurrence, or for an object a weak reference answered to expire.
// What it watches is known only once the process has evaluated, so the body
// makes one outside any loop that repeats its stop and, at each stop, has it
// watch what that evaluation reached, which takes storage only where more is
// watched than at any stop before. What it watches stands until the next stop
// has it watch other places, or until it ends; an occurrence reaching it while
// the execution runs wakes nothing, since the body tests afresh once it
// carries on. It holds nothing it watches, so what the evaluation held is let
// go once it has enrolled: an expiry that follows is told only once the
// process has stopped here, after the execution hands control back. Each
// construct built on it says for itself what starting a stopped process again
// asks (LRM 9.7), and each is an event control its process decides or a
// `wait` condition, which LRM 12.4.2.1 names as a violation report flush point
// when it resumes the process.
class ReachedPlacesAwaiter : public WatchingAwaiter {
 public:
  ReachedPlacesAwaiter(const ReachedPlacesAwaiter&) = delete;
  auto operator=(const ReachedPlacesAwaiter&) -> ReachedPlacesAwaiter& = delete;
  ReachedPlacesAwaiter(ReachedPlacesAwaiter&&) = delete;
  auto operator=(ReachedPlacesAwaiter&&) -> ReachedPlacesAwaiter& = delete;
  ~ReachedPlacesAwaiter() override;

  void Stop(Stopping& stopping) override;

 protected:
  ReachedPlacesAwaiter();

  // Watches what `reports` reached, leaving each empty for the evaluation
  // after.
  void WatchReached(std::span<AccessReport* const> reports);
};

// Waiting for a condition the body itself tests (LRM 9.4.3), where what the
// condition reads is known only once it is evaluated. It watches what the last
// test reached, and starting again after the process was stopped is the body's
// loop testing once more, as for any condition (LRM 9.7).
class RecollectingConditionAwaiter final : public ReachedPlacesAwaiter {
 public:
  RecollectingConditionAwaiter();
  RecollectingConditionAwaiter(const RecollectingConditionAwaiter&) = delete;
  auto operator=(const RecollectingConditionAwaiter&)
      -> RecollectingConditionAwaiter& = delete;
  RecollectingConditionAwaiter(RecollectingConditionAwaiter&&) = delete;
  auto operator=(RecollectingConditionAwaiter&&)
      -> RecollectingConditionAwaiter& = delete;
  ~RecollectingConditionAwaiter() override;

  // Watches what the test just made reached, as `reports` hold it.
  void Watch(std::span<AccessReport* const> reports);

  void StopAgain(Stopping& stopping) override;
};

// Waiting for an event control its process decides: every place the last
// evaluation reached wakes it, and the process evaluates again to learn whether
// that was an event and what the expression reaches now (LRM 4.5, 9.4.2).
// Starting again after the process was stopped measures from what the
// expression is worth then, not from what it was worth before (LRM 9.7); that
// is an evaluation, so it is left to the process, which arms the observations
// on its next one, and the wait holds them to disarm them until then.
class RecollectingEventAwaiter final : public ReachedPlacesAwaiter {
 public:
  RecollectingEventAwaiter();
  RecollectingEventAwaiter(const RecollectingEventAwaiter&) = delete;
  auto operator=(const RecollectingEventAwaiter&)
      -> RecollectingEventAwaiter& = delete;
  RecollectingEventAwaiter(RecollectingEventAwaiter&&) = delete;
  auto operator=(RecollectingEventAwaiter&&)
      -> RecollectingEventAwaiter& = delete;
  ~RecollectingEventAwaiter() override;

  // Watches what the evaluation of `observations` just made reached, as
  // `reports` hold it, one report per observation.
  void Watch(
      std::span<AccessReport* const> reports,
      std::span<const Observation* const> observations);

  void StopAgain(Stopping& stopping) override;

 private:
  std::vector<Observation> observations_;
};

// A wait on one trigger per leaf, the storage it watches fixed for as long as
// the body holding it runs: what a change there is measured from is taken where
// the wait begins, and only an occurrence while the body is parked on it is
// one. An empty span is a wait that is never woken. The leaves are read here
// and not kept.
[[nodiscard]] auto WaitOn(std::span<const Trigger> triggers) -> StandingAwaiter;

// The same for a `wait (cond)`, on one trigger per place the condition reads:
// any change of one of them is an occurrence, after which the body tests again.
[[nodiscard]] auto WaitUntil(std::span<const Trigger> triggers)
    -> StandingConditionAwaiter;

// The wait of an `always_comb` or `always_latch` whose body accesses what
// `summary` states, run on `on`, on its implicit list, for each dialect: a
// per-change observer, and a per-interval one. Each states the dialect of the
// process making it, whose executions are then intervals or not.
[[nodiscard]] auto WaitPerChangeOnImplicitList(
    const abi::AccessSummary* summary, const void* on) -> StandingAwaiter;
[[nodiscard]] auto WaitPerIntervalOnImplicitList(
    const abi::AccessSummary* summary, const void* on) -> PerIntervalAwaiter;

// The wait of a continuous assignment or a procedural continuous assignment,
// on one trigger per source element of its expression, or on each part
// `summary` states its body reads, run on `on`. Such a process is sensitive to
// those elements whenever it executes, and its own update is a change of one of
// them like any other (LRM 4.5, 4.9.1, 4.9.2): a change that reaches the wait
// while the process executes is kept, and the process's next stop evaluates it
// again in the active region of this time step instead of waiting.
[[nodiscard]] auto WaitContinuouslyOn(std::span<const Trigger> triggers)
    -> ContinuousAwaiter;
[[nodiscard]] auto WaitContinuouslyOnReads(
    const abi::AccessSummary* summary, const void* on) -> ContinuousAwaiter;

// The wait of an event control its process decides, and of a `wait (cond)`
// whose places its evaluation learns, watching nothing until a stop has it
// watch what an evaluation reached.
[[nodiscard]] auto WaitRecollectingEvent() -> RecollectingEventAwaiter;
[[nodiscard]] auto WaitRecollectingCondition() -> RecollectingConditionAwaiter;

}  // namespace lyra::runtime

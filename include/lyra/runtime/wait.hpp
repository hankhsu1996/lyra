#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/time.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/trigger.hpp"

namespace lyra::runtime {

struct Activation;
class Awaiter;
struct ErasedReference;
class RuntimeEffects;

// What an execution stopping at a wait carries on at, as the awaiter answers it
// and the scheduler arranges it. Each construct knows which of these its wait
// is; only the scheduler knows the time it is now and how to queue an
// activation, so the awaiter states one and the scheduler does the rest.

// What it waits for has already happened, so it carries on without stopping.
struct WithoutStopping {};

// When an occurrence reaches one of the awaiter's memberships and is an event
// for it: a value change, a trigger, a join, a termination.
struct OnAnOccurrence {};

// Later in the time step it stopped in, in `region` of the region set the
// execution runs in: a continuous process its own update changed is evaluated
// again in the Active or Reactive region (LRM 4.5, 4.9.1), a `#0` delay
// resumes in the Inactive or Re-Inactive region (LRM 4.4.2.3, 4.4.2.7), a
// nonblocking assignment's carrier in the NBA or Re-NBA region (LRM 4.4.2.4,
// 4.4.2.8).
struct LaterInThisTimeStep {
  RegionInSet region;
};

// At the time step `when`, in the region the execution runs in, Active or
// Reactive (LRM 4.4.2.2, 24.3.1); a time already reached is now.
struct AtTime {
  SimTime when;
};

// In `region` itself of the time slot at `when`, this one or a later one,
// whatever region set the execution runs in, because the construct names the
// region rather than its thread: a synchronous drive lands in Re-NBA (LRM
// 14.16).
struct InRegion {
  support::Region region;
  SimTime when;
};

using Resumption = std::variant<
    WithoutStopping, OnAnOccurrence, LaterInThisTimeStep, AtTime, InRegion>;

class CallbackWatch;
class DumpWatch;
class ProgramThreads;
class PropertyEvaluation;
class Reaction;
class SampledValue;
class SourceFollower;

// What is enrolled on a place to be told of what happens there: the awaiter of
// a wait, told so that the execution parked on it may be woken; a static
// process whose body stops only at the head of its loop, told directly, since
// the wait it subscribed once is the only thing it ever waits on; a sampled
// value, which wakes nothing; what keeps forced storage showing its source,
// which wakes nothing either; a program, told as each of its initial
// procedures ends, which ends the rest of its threads at once once they all
// have (LRM 24.3); an expect statement's evaluation, told of each tick of its
// clock and each change its disable condition reads, which wakes nothing
// either (LRM 16.17); a value dump recording the place, which wakes nothing
// and records the change at the end of the time step (LRM 21.7.1.4); or a
// callback foreign code placed on the place, told of each write as it lands
// and called at the occurrence (LRM 38.36.1).
using Observer = std::variant<
    Awaiter*, Reaction*, SampledValue*, SourceFollower*, ProgramThreads*,
    PropertyEvaluation*, DumpWatch*, CallbackWatch*>;

// How the writes of a place reach a membership: each as it lands; or, for the
// wait of an `always_comb` or `always_latch` in a design built to coalesce
// combinational updates, the net change an interval leaves when it ends and
// any write no interval accumulated as it lands (LRM 9.2.2.2).
enum class WritesTold : std::uint8_t {
  kEach,
  kNetChangePerInterval,
};

// One place an observer watches: an observable, a join, a `wait fork`
// condition, a process's termination. It stands for as long as the observer
// does, so what an awaiter watches is enrolled on once however often the
// execution stops there.
struct WaitMembership : IntrusiveListNode<WaitMembership> {
  // A null awaiter on the sentinel a list embeds to close its ring.
  Observer observer = static_cast<Awaiter*>(nullptr);

  WritesTold told = WritesTold::kEach;

  // The member of a scope the place was reached through, where it was reached
  // through a reference bound into one (LRM 23.3.3). A force on that member
  // makes it name other storage (LRM 10.6.2), and what was enrolled through it
  // is then enrolled there.
  const ErasedReference* through = nullptr;

  // Which positions the wait reads of the storage it is enrolled on. It bounds
  // what a change to that storage could do to the wait, so a change confined
  // outside it needs no further question asked; none is the whole of it, which
  // bounds nothing.
  std::optional<PositionRun> reads;

  // What decides whether reaching this membership is an event for the wait
  // (LRM 9.4.2): reaching it is a candidacy, and this decides. It holds nothing
  // where it decides nothing -- an implicit sensitivity on a part a write tells
  // of, which being reached decides, or for a per-interval observer the net
  // change an interval left and being reached by any other write; a join. It
  // is held rather than pointed at, so it lives as long as anything watching
  // for that wait does.
  Observation observation;

  // The reaction told here, where being reached is all this decides and a wake
  // places the reaction in a queue, which is what nearly every occurrence
  // meets; none otherwise. Each of those is fixed once the membership is
  // enrolled, so this is answered then, and an occurrence asks it alone.
  Reaction* woken_by_reaching = nullptr;
};

// Whether `membership` is told of a write an interval accumulated only by the
// net change the interval leaves.
[[nodiscard]] constexpr auto ToldPerInterval(const WaitMembership& membership)
    -> bool {
  switch (membership.told) {
    case WritesTold::kEach:
      return false;
    case WritesTold::kNetChangePerInterval:
      return true;
  }
  return false;
}

// Links `membership`, for `observer` told of writes as `told` says, on the
// place `watched` names: reached through what the place was reached through,
// reading the bits it reads, and an event where what decides it for `watched`
// says so. Storage that belongs to nothing has no place to link it on.
void EnrolOnPlace(
    WaitMembership& membership, Observer observer, WritesTold told,
    const Trigger& watched);

// How one kind of wait waits -- a timing control, or the sensitivity of a
// continuous process: what it watches, and what it answers when the execution
// stops at it and when a stopped execution is started again (LRM 9.7). It is
// the awaiter of the execution's `co_await`, in the C++ sense: the object the
// suspension asks how to suspend and how to be woken.
//
// It owns its memberships, which stand for its whole life, and names the
// activation parked on it only while one is. Reaching a membership asks it
// whether that activation, if any, is woken -- so a change while the execution
// runs, or while it is stopped from outside, wakes nothing, and nothing has to
// be withdrawn for that to hold. A reaction's wait tells the reaction instead,
// which holds whether it waits, and asks the wait only what its construct
// decides.
//
// The scheduler reaches every kind through this surface without asking which
// construct it came from.
class Awaiter {
 public:
  Awaiter() = default;
  Awaiter(const Awaiter&) = delete;
  auto operator=(const Awaiter&) -> Awaiter& = delete;
  // Non-movable: each place it enrols on points at its memberships.
  Awaiter(Awaiter&&) = delete;
  auto operator=(Awaiter&&) -> Awaiter& = delete;
  // Defined in this class's own source file, because a class whose virtual
  // functions are all written in a header is emitted into every translation
  // unit that builds one.
  virtual ~Awaiter();

  // What the execution stopping here carries on at.
  virtual auto Begin() -> Resumption = 0;

  // The same, after the execution was stopped from outside and started again
  // (LRM 9.7). The standard gives each construct its own rule there, and for
  // most of them it is the same answer asked afresh: a delay still resumes at
  // the deadline it holds, and a join is asked whether its branches are done.
  virtual auto Resuming() -> Resumption {
    return Begin();
  }

  // The execution parked here is about to be stopped from outside (LRM 9.7),
  // still parked, so it stops listening for what it waits for. Most waits have
  // nothing to do then.
  virtual void Suspending() {
  }

  // Whether a process resuming from this wait reaches a violation report flush
  // point (LRM 12.4.2.1), discarding the reports it still has pending. The LRM
  // names two: resuming from an event control or a wait statement, and an
  // always_comb / always_latch resumed by a transition on what it reads. Time
  // passing is not one of them, so each construct answers for its own
  // suspension rather than the resume path guessing from the queue it came off.
  [[nodiscard]] virtual auto IsReportFlushPoint() const -> bool = 0;

  // The activation an occurrence reaching `membership` wakes: the one parked
  // here, where one is and the occurrence is an event for it. Waking it is
  // what ends its being parked. Nothing parked means nothing to wake, so a
  // change while the activation runs -- its own writes among them -- or while
  // it is stopped wakes no one; what the awaiter keeps of it is its own.
  [[nodiscard]] auto WokenBy(const WaitMembership& membership) -> Activation* {
    if (parked_ == nullptr) {
      ReachedWhileNotWaiting();
      return nullptr;
    }
    if (!membership.observation.Fires() || !Holds()) {
      return nullptr;
    }
    return parked_;
  }

  // An occurrence reached a membership while what waits here was not waiting:
  // it runs, waits in a queue to run, or was stopped from outside. A
  // procedure's timing control waits only for what happens once it is reached
  // (LRM 9.4.2), so it asks afresh at its next stop; a continuous process is
  // sensitive while it runs too (LRM 4.9.1), so its wait keeps a change made
  // then.
  virtual void ReachedWhileNotWaiting() {
  }

 protected:
  // An awaiter that watches up to `places` places. How many there are is
  // settled by what it is built from -- the list an event control names, the
  // branches of a fork -- so its memberships are made here, all at once.
  explicit Awaiter(std::size_t places);

  // Enrols on the place `trigger` watches, for this awaiter's whole life.
  void EnrolOnLeaf(const Trigger& trigger);
  // The same, told as `observer` and of writes as `told` says: a wait that
  // stands for the whole life of what built it tells whatever that execution
  // says it is told as.
  void EnrolOnLeafAs(
      Observer observer, WritesTold told, const Trigger& trigger);

  // Enrols on `target`, which fires unconditionally, for this awaiter's whole
  // life.
  void EnrolOn(IntrusiveList<WaitMembership>& target);

  // Takes what the observation of each leaf enrolled on watches now as what
  // later changes are measured from (LRM 9.4.2): where the wait begins, and
  // again where a stopped execution waits afresh (LRM 9.7). A leaf that being
  // reached decides holds nothing to arm.
  void ArmObservations();

 private:
  // An activation is parked here by naming this awaiter, and the two are kept
  // in step in one place, the activation's own parking and withdrawing.
  friend struct Activation;

  // The next of its memberships, unlinked until it is enrolled.
  [[nodiscard]] auto NextMembership() -> WaitMembership&;

  // Whether what this waits for holds now, asked once an occurrence that is an
  // event for it reached it while an activation is parked. A wait for a state
  // rather than for an occurrence -- branches having terminated, a process
  // having no live child -- is reached by each change on the way there, and
  // only the last of them is the one it waits for.
  [[nodiscard]] virtual auto Holds() const -> bool {
    return true;
  }

  // One block, of as many as the awaiter was built to watch and never resized,
  // because the places enrolled on point at these.
  std::vector<WaitMembership> memberships_;
  std::size_t enrolled_ = 0;
  // The observations of the leaves enrolled on that hold something to arm, so
  // a wait whose leaves being reached decides arms nothing.
  std::vector<Observation> armed_;
  Activation* parked_ = nullptr;
};

// A wait for a state rather than for an occurrence: branches having
// terminated, a process having no live child, another process having
// terminated. Each such state, once reached, stays reached, so the execution
// carries on without stopping where it already holds, waits for the change
// that makes it hold otherwise, and asks the same afresh when it is started
// again after being stopped (LRM 9.7).
class StateAwaiter : public Awaiter {
 public:
  auto Begin() -> Resumption final;

 protected:
  using Awaiter::Awaiter;

 private:
  [[nodiscard]] auto Holds() const -> bool override = 0;
};

// What a body holds for one timing control -- in its frame, or a reaction in
// itself: the awaiter its construct needs, at an address that does not move
// however the frame moves the holder. It is built before the execution first
// stops at it and ends with the scope that holds it, and ending it ends every
// membership the awaiter made, on every way out of that scope.
class Wait {
 public:
  // A wait not yet built: storage held for one, which the body that builds
  // the wait moves it into.
  Wait();
  explicit Wait(std::unique_ptr<Awaiter> awaiter);

  Wait(const Wait&) = delete;
  auto operator=(const Wait&) -> Wait& = delete;
  Wait(Wait&&) noexcept;
  auto operator=(Wait&&) noexcept -> Wait&;
  ~Wait();

  [[nodiscard]] auto Awaited() -> Awaiter& {
    return *awaiter_;
  }

 private:
  std::unique_ptr<Awaiter> awaiter_;
};

// The wait whose awaiter is a `Kind` built from `arguments`.
template <class Kind, class... Arguments>
[[nodiscard]] auto MakeWait(Arguments&&... arguments) -> Wait {
  return Wait{std::make_unique<Kind>(std::forward<Arguments>(arguments)...)};
}

// Parks what is running -- a thread's innermost frame -- at `wait`, answering
// whether the caller must give up control. This is the one way a body stops
// to wait.
auto ParkAt(RuntimeEffects& services, Wait* wait) -> bool;

// The dual of parking: `activation` is runnable now, so it is parked on no
// awaiter and sits in no queue until its body stops again, and nothing it was
// waiting on can wake it a second time. Where the LRM counts resuming from the
// wait as a report flush point, the activation records that its resumption
// is one (LRM 12.4.2.1, 16.4.2).
void ConsumeWait(Activation* activation);

}  // namespace lyra::runtime

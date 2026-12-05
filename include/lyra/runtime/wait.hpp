#pragma once

#include <array>
#include <coroutine>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <type_traits>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/time.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/support/region.hpp"

namespace lyra::runtime {

struct Activation;
class Awaiter;
struct ErasedReference;
class RuntimeEffects;
class Schedulable;

// An execution stopping at a wait, and the scheduler's verbs that place it
// where it carries on. The wait's awaiter calls the one its construct means:
// each construct knows which it is, and only the scheduler knows the time it
// is now and how to queue an execution.
class Stopping {
 public:
  // Where the verb the awaiter called left the execution.
  enum class Placement : std::uint8_t {
    kCarriesOn,
    kInAQueue,
    kUntilAnOccurrence,
    kUnderAForeignCall,
  };

  // `execution`, which runs in `regions`, stops.
  Stopping(
      RuntimeEffects& effects, Schedulable& execution,
      RegionSet regions) noexcept;

  // It does not stop: what it waits for has already happened.
  void CarriesOn() noexcept;

  // Placed nowhere: an occurrence that reaches one of the awaiter's
  // memberships and is an event for it wakes it -- a value change, a trigger,
  // a join, a termination.
  void UntilAnOccurrence() noexcept;

  // Later in the time step it stopped in, in `region` of its region set: a
  // continuous process its own update changed is evaluated again in the Active
  // or Reactive region (LRM 4.5, 4.9.1), a `#0` delay resumes in the Inactive
  // or Re-Inactive region (LRM 4.4.2.3, 4.4.2.7), a nonblocking assignment's
  // carrier in the NBA or Re-NBA region (LRM 4.4.2.4, 4.4.2.8).
  void LaterInThisTimeStep(RegionInSet region);

  // At the time step `when`, in the Active or Reactive region of its region
  // set (LRM 4.4.2.2, 24.3.1). A time already reached leaves nothing to wait
  // for, so it carries on without stopping.
  void At(SimTime when);

  // In `region` itself of the time slot at `when`, this one or a later one,
  // whatever region set it runs in, because the construct names the region
  // rather than its thread: a synchronous drive lands in Re-NBA (LRM 14.16).
  void InRegion(support::Region region, SimTime when);

  // Under a call of a foreign task that consumed time and has not returned
  // (LRM 35.5.1.1): the call holds the thread on a stack of its own, and the
  // thread carries the execution on once the call returns, so it is placed
  // nowhere and waits on nothing.
  void UnderAForeignCall() noexcept;

  [[nodiscard]] auto Placed() const noexcept -> Placement {
    return placed_;
  }

 private:
  RuntimeEffects* effects_;
  Schedulable* execution_;
  RegionSet regions_;
  Placement placed_ = Placement::kCarriesOn;
};

class CallbackWatch;
class DumpWatch;
class ProgramThreads;
class PropertyEvaluation;
class Reaction;
class SampledValue;
class SourceFollower;
class WatchingAwaiter;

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
    WatchingAwaiter*, Reaction*, SampledValue*, SourceFollower*,
    ProgramThreads*, PropertyEvaluation*, DumpWatch*, CallbackWatch*>;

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
  Observer observer = static_cast<WatchingAwaiter*>(nullptr);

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

// What a process resuming from a wait does with the violation reports it still
// has pending (LRM 12.4.2.1). The standard names two flush points: resuming
// from an event control or a wait statement, and an `always_comb` or
// `always_latch` resumed by a transition on what it reads. Time passing is not
// one of them, so each construct states which its wait is rather than the
// resume path guessing from the queue the process came off.
enum class OnResuming : std::uint8_t {
  kKeepsPendingReports,
  kFlushesPendingReports,
};

// How one kind of wait waits -- a timing control, or the sensitivity of a
// continuous process: what it watches, and where it places the execution that
// stops at it and one stopped from outside that is started again (LRM 9.7). It
// is the awaiter of the execution's `co_await`, in the C++ sense: the object
// the suspension hands what suspends, which places it and answers whether it
// suspends at all.
//
// It names the activation parked on it only while one is.
//
// The scheduler reaches every kind through this surface without asking which
// construct it came from: what a construct means is where it places what stops
// at it, through the scheduler's verbs.
class Awaiter {
 public:
  Awaiter(const Awaiter&) = delete;
  auto operator=(const Awaiter&) -> Awaiter& = delete;
  // Non-movable: an activation parked on it, and each place one that watches
  // places enrols on, points at it.
  Awaiter(Awaiter&&) = delete;
  auto operator=(Awaiter&&) -> Awaiter& = delete;
  // Defined in this class's own source file, because a class whose virtual
  // functions are all written in a header is emitted into every translation
  // unit that builds one.
  virtual ~Awaiter();

  // `stopping` stops here, and is placed where its construct says it carries
  // on.
  virtual void Stop(Stopping& stopping) = 0;

  // The same, for an execution stopped from outside and started again (LRM
  // 9.7). The standard gives each construct its own rule there, and for most
  // of them it is the same placement asked afresh: a delay still resumes at the
  // deadline it holds, and a join is asked whether its branches are done.
  virtual void StopAgain(Stopping& stopping) {
    Stop(stopping);
  }

  // The execution parked here is about to be stopped from outside (LRM 9.7),
  // still parked, so it stops listening for what it waits for. Most waits have
  // nothing to do then.
  virtual void Suspending() {
  }

  // Whether a process resuming from this wait reaches a violation report flush
  // point (LRM 12.4.2.1), discarding the reports it still has pending. Read on
  // every resume, so each construct states it once, as it builds its awaiter.
  [[nodiscard]] auto IsReportFlushPoint() const -> bool {
    switch (on_resuming_) {
      case OnResuming::kFlushesPendingReports:
        return true;
      case OnResuming::kKeepsPendingReports:
        return false;
    }
    return false;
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
  explicit Awaiter(OnResuming on_resuming) : on_resuming_(on_resuming) {
  }

  [[nodiscard]] auto Parked() const -> Activation* {
    return parked_;
  }

 private:
  // An activation is parked here by naming this awaiter, and the two are kept
  // in step in one place, the activation's own parking and withdrawing.
  friend struct Activation;

  Activation* parked_ = nullptr;
  OnResuming on_resuming_;
};

// An awaiter woken by what happens at places it watches -- a value change, a
// trigger, a join, a termination -- rather than by time passing or a region
// being reached. It owns its memberships, which stand for its whole life.
// Reaching one asks it whether the activation parked on it, if any, is woken
// -- so a change while the execution runs, or while it is stopped from
// outside, wakes nothing, and nothing has to be withdrawn for that to hold. A
// reaction's wait tells the reaction instead, which holds whether it waits,
// and asks the wait only what its construct decides.
class WatchingAwaiter : public Awaiter {
 public:
  // The activation an occurrence reaching `membership` wakes: the one parked
  // here, where one is and the occurrence is an event for it. Waking it is
  // what ends its being parked. Nothing parked means nothing to wake, so a
  // change while the activation runs -- its own writes among them -- or while
  // it is stopped wakes no one; what the awaiter keeps of it is its own.
  [[nodiscard]] auto WokenBy(const WaitMembership& membership) -> Activation* {
    Activation* const parked = Parked();
    if (parked == nullptr) {
      ReachedWhileNotWaiting();
      return nullptr;
    }
    if (!membership.observation.Fires() || !Holds()) {
      return nullptr;
    }
    return parked;
  }

 protected:
  // An awaiter that watches up to `places` places. How many there are is
  // settled by what it is built from -- the list an event control names, the
  // branches of a fork -- so its memberships are made here, all at once.
  WatchingAwaiter(OnResuming on_resuming, std::size_t places);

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
  // reached decides holds nothing to arm. Each membership holds its leaf's
  // observation already, so that is what is armed, and a wait that never arms
  // holds nothing more for it.
  void ArmObservations();

 private:
  // Whether what this waits for holds now, asked once an occurrence that is an
  // event for it reached it while an activation is parked. A wait for a state
  // rather than for an occurrence -- branches having terminated, a process
  // having no live child -- is reached by each change on the way there, and
  // only the last of them is the one it waits for.
  [[nodiscard]] virtual auto Holds() const -> bool {
    return true;
  }

  // The next of its memberships, unlinked until it is enrolled.
  [[nodiscard]] auto NextMembership() -> WaitMembership&;

  // One block, of as many as the awaiter was built to watch and never resized,
  // because the places enrolled on point at these.
  std::vector<WaitMembership> memberships_;
  std::size_t enrolled_ = 0;
};

// A wait for a state rather than for an occurrence: branches having
// terminated, a process having no live child, another process having
// terminated. Each such state, once reached, stays reached, so the execution
// carries on without stopping where it already holds, waits for the change
// that makes it hold otherwise, and asks the same afresh when it is started
// again after being stopped (LRM 9.7).
class StateAwaiter : public WatchingAwaiter {
 public:
  void Stop(Stopping& stopping) final;

 protected:
  using WatchingAwaiter::WatchingAwaiter;

 private:
  [[nodiscard]] auto Holds() const -> bool override = 0;
};

// What a body holds for one timing control -- in its frame, or a reaction in
// itself: the awaiter its construct needs, held in place, as a C++ awaiter is
// a temporary of the frame and a Rust future is a field of its task. The
// constructs are a closed set, so the storage is the largest of their awaiters,
// as an enumeration is as large as its largest alternative; an awaiter is built
// where it is held and never moves, since the places it enrols on point at it.
// It is built before the execution first stops at it and ends with the scope
// that holds it, and ending it ends every membership the awaiter made, on every
// way out of that scope.
class Wait {
 public:
  // A wait not yet built: storage held for one, which the body that builds the
  // wait builds it in.
  Wait() noexcept = default;

  // The wait whose awaiter is the kind `kind` names, built from `arguments`.
  template <class Kind, class... Arguments>
  explicit Wait(std::type_identity<Kind> kind, Arguments&&... arguments)
      : awaiter_(
            std::construct_at(
                Room<typename decltype(kind)::type>(),
                std::forward<Arguments>(arguments)...)) {
  }

  Wait(const Wait&) = delete;
  auto operator=(const Wait&) -> Wait& = delete;
  Wait(Wait&&) = delete;
  auto operator=(Wait&&) -> Wait& = delete;
  ~Wait();

  [[nodiscard]] auto Awaited() -> Awaiter& {
    return *awaiter_;
  }

  // Ends the awaiter, and every membership it made, ahead of the holder's own
  // end, leaving a wait not yet built.
  void End() noexcept;

  // A body stops here with `co_await`, which hands over the frame stopping, as
  // a C++ awaiter is handed the coroutine suspending at it. Whether it gives
  // up control is the awaiter's to say, so it is asked once the frame is
  // stopping; coming back -- at once or once woken -- is a point the execution
  // regains control, where a target it is inside may have been disabled (LRM
  // 9.6.2).
  [[nodiscard]] static auto await_ready() noexcept -> bool {
    return false;
  }
  template <class Promise>
  auto await_suspend(std::coroutine_handle<Promise> stopping) -> bool {
    return Park(stopping.promise().activation);
  }
  static void await_resume();

 private:
  // Out of line, because the parking is the library's and would otherwise be
  // compiled again by each unit that stops.
  auto Park(Activation& stopping) -> bool;

  // As large as the largest awaiter a construct builds. One holding more keeps
  // the rest elsewhere, so that every wait is not as large as the rarest.
  static constexpr std::size_t kCapacity = 88;

  // The storage, as the room for an awaiter of the kind `Kind`.
  template <class Kind>
  auto Room() -> Kind* {
    static_assert(sizeof(Kind) <= kCapacity && alignof(Kind) <= alignof(void*));
    void* const room = storage_.data();
    return static_cast<Kind*>(room);
  }

  alignas(void*) std::array<std::byte, kCapacity> storage_{};
  // The awaiter built in the storage above; none in a wait not yet built.
  Awaiter* awaiter_ = nullptr;
};

// The wait whose awaiter is a `Kind` built from `arguments`.
template <class Kind, class... Arguments>
[[nodiscard]] auto MakeWait(Arguments&&... arguments) -> Wait {
  return Wait{
      std::type_identity<Kind>{}, std::forward<Arguments>(arguments)...};
}

// Parks `stopping`, the frame that reached `wait`, there, answering whether
// that frame must give up control. This is the one way a body stops to wait.
auto ParkAt(RuntimeEffects& services, Activation& stopping, Wait& wait) -> bool;

// The dual of parking: `activation` is runnable now, so it is parked on no
// awaiter and sits in no queue until its body stops again, and nothing it was
// waiting on can wake it a second time. Where the LRM counts resuming from the
// wait as a report flush point, the activation records that its resumption
// is one (LRM 12.4.2.1, 16.4.2).
void ConsumeWait(Activation* activation);

}  // namespace lyra::runtime

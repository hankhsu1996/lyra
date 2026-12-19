#pragma once

#include <bit>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/region.hpp"

namespace lyra::runtime {

struct Activation;
class Awaiter;
struct ErasedReference;
struct ExecutionContext;
class RegionQueue;
class RuntimeEffects;

// What reached a wait since it last began while what waits there was not
// waiting: nothing, something while it waited in a queue or was stopped from
// outside, or something while it executed. A procedure's timing control
// measures afresh from what any of them left (LRM 9.4.2); a continuous process
// runs again where a change reached it while it executed, which may have
// followed its reading (LRM 4.9.1).
enum class ReachSinceWaitBegan : std::uint8_t {
  kNone,
  kWhileNotExecuting,
  kWhileExecuting,
};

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

  // `execution`, which runs in `regions`, stops. `reached` is what reached the
  // wait since it began, where the wait tells the execution and the execution
  // saw it; a wait an activation parks on is told itself, and sees it there.
  Stopping(
      RuntimeEffects& effects, Schedulable& execution, RegionSet regions,
      ReachSinceWaitBegan reached = ReachSinceWaitBegan::kNone) noexcept;

  // Whether anything reached the wait since it began.
  [[nodiscard]] auto WasReached() const noexcept -> bool {
    switch (reached_) {
      case ReachSinceWaitBegan::kNone:
        return false;
      case ReachSinceWaitBegan::kWhileNotExecuting:
      case ReachSinceWaitBegan::kWhileExecuting:
        return true;
    }
    return true;
  }
  // Whether anything reached the wait while the execution executed.
  [[nodiscard]] auto WasReachedWhileExecuting() const noexcept -> bool {
    switch (reached_) {
      case ReachSinceWaitBegan::kNone:
      case ReachSinceWaitBegan::kWhileNotExecuting:
        return false;
      case ReachSinceWaitBegan::kWhileExecuting:
        return true;
    }
    return true;
  }

  // It does not stop: what it waits for has already happened.
  void CarriesOn() noexcept;

  // Placed nowhere: an occurrence that reaches one of the awaiter's
  // memberships and is an event for it wakes it -- a value change, a trigger,
  // a join, a termination.
  void UntilAnOccurrence() noexcept;

  // Later in the time step it stopped in, in `region` of its region set: a
  // continuous process whose operand changed while it executed is evaluated
  // again in the Active or Reactive region (LRM 4.5, 4.9.1), a `#0` delay
  // resumes in the Inactive or Re-Inactive region (LRM 4.4.2.3, 4.4.2.7), a
  // nonblocking assignment's carrier in the NBA or Re-NBA region
  // (LRM 4.4.2.4, 4.4.2.8).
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
  ReachSinceWaitBegan reached_;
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
//
// One is held for every place every waiting process watches, so it takes one
// word: which kind it is lies in the low bits of the pointer, which every kind,
// being aligned to a word, leaves clear, as LLVM's `PointerUnion` keeps it. It
// is read as the variant of the kinds, so each reader still says what every
// kind means to it.
class Observer {
 public:
  using Kind = std::variant<
      WatchingAwaiter*, Reaction*, SampledValue*, SourceFollower*,
      ProgramThreads*, PropertyEvaluation*, DumpWatch*, CallbackWatch*>;

  Observer() = default;

  template <class T>
  explicit Observer(T* held) noexcept
      : word_(std::bit_cast<std::uintptr_t>(held) | kKindOf<T>) {
    static_assert(alignof(T) > kKindBits);
  }

  [[nodiscard]] auto Get() const noexcept -> Kind {
    Kind kind;
    const std::uintptr_t word = word_;
    [&]<std::size_t... I>(std::index_sequence<I...>) {
      (TakeIfKind<I>(kind, word), ...);
    }(std::make_index_sequence<std::variant_size_v<Kind>>{});
    return kind;
  }

  // The observer where it is a `T`, none otherwise.
  template <class T>
  [[nodiscard]] auto GetIf() const noexcept -> T* {
    return (word_ & kKindBits) == kKindOf<T>
               ? std::bit_cast<T*>(word_ & ~kKindBits)
               : nullptr;
  }

 private:
  static constexpr std::uintptr_t kKindBits = 0b111;
  static_assert(std::variant_size_v<Kind> <= kKindBits + 1);

  template <class T>
  static constexpr std::uintptr_t kKindOf =
      Kind(std::in_place_type<T*>, nullptr).index();

  // Makes `kind` the observer `word` holds, where it is of the kind `I`.
  template <std::size_t I>
  static void TakeIfKind(Kind& kind, std::uintptr_t word) noexcept {
    if ((word & kKindBits) == I) {
      kind.emplace<I>(std::bit_cast<std::variant_alternative_t<I, Kind>>(
          word & ~kKindBits));
    }
  }

  std::uintptr_t word_ = 0;
};

// How the writes of a place reach a membership: each as it lands; or, for the
// wait of an `always_comb` or `always_latch` in a design built to coalesce
// combinational updates, the net change an interval leaves when it ends and
// any write no interval accumulated as it lands (LRM 9.2.2.2).
enum class WritesTold : std::uint8_t {
  kEach,
  kNetChangePerInterval,
};

// What decides whether reaching a membership is an event for its wait
// (LRM 9.4.2), and the member of a scope the place was reached through, where
// it was reached through a reference bound into one (LRM 23.3.3): a force on
// that member makes it name other storage (LRM 10.6.2), and what was enrolled
// through it is then enrolled there.
//
// A membership holds one of the two at most nearly always -- nearly every wait
// on a net is reached through a member and decided by being reached -- so the
// one it holds is one word, which of them in its low bits, as LLVM's
// `PointerUnion` keeps one of several pointers; the two are held apart, and
// pointed at, only where both are.
class DecidingAndThrough {
 public:
  DecidingAndThrough() = default;
  DecidingAndThrough(const DecidingAndThrough&) = delete;
  auto operator=(const DecidingAndThrough&) -> DecidingAndThrough& = delete;
  DecidingAndThrough(DecidingAndThrough&&) = delete;
  auto operator=(DecidingAndThrough&&) -> DecidingAndThrough& = delete;
  ~DecidingAndThrough();

  // Holds `deciding` and `through` in place of what it held.
  void Hold(Observation deciding, const ErasedReference* through);

  // What decides whether reaching it is an event; none where being reached
  // decides -- an implicit sensitivity on a part a write tells of, or for a
  // per-interval observer the net change an interval left and being reached
  // by any other write; a join; an edge with no qualifier, which the write
  // decides. A share of it is held, so it lives as long as anything watching
  // for that wait does.
  [[nodiscard]] auto Deciding() const noexcept -> ArmedObservation*;

  // The member it was reached through, none where it was reached directly.
  [[nodiscard]] auto Through() const noexcept -> const ErasedReference*;

 private:
  // Both, each as the word would hold it alone: a share of what decides, and
  // the member.
  struct Both {
    ArmedObservation* deciding;
    const ErasedReference* through;
  };
  // What the word is the address of.
  enum Kind : std::uintptr_t {
    kThrough = 0,
    kDeciding = 1,
    kBoth = 2,
  };
  static constexpr std::uintptr_t kKindBits = 0b11;

  [[nodiscard]] auto KindHeld() const noexcept -> Kind {
    return static_cast<Kind>(word_ & kKindBits);
  }
  template <class T>
  [[nodiscard]] auto Address() const noexcept -> T* {
    return std::bit_cast<T*>(word_ & ~kKindBits);
  }

  void Release() noexcept;

  std::uintptr_t word_ = 0;
};

// What being reached alone puts in a queue, where that is all reaching a
// membership decides for its observer: a reaction its wait tells, or the update
// of a drive the run carries, which a follower of the drive's object queues.
// Either is placed in the queue of the active region of its region set, once
// however often it is reached before it runs, and placing it asks nothing of
// the occurrence. Its operations are defined where both are whole.
class QueuedByReaching {
 public:
  explicit QueuedByReaching(Reaction& reaction) noexcept : queued_(&reaction) {
  }
  explicit QueuedByReaching(SourceFollower& follower) noexcept
      : queued_(&follower) {
  }

  // The region set it runs in.
  [[nodiscard]] auto Regions() const -> RegionSet;

  // What it runs in.
  [[nodiscard]] auto Context() const -> ExecutionContext;

  // Reached alone by one occurrence among those of several memberships, all
  // placed into one queue through `woken` in turn: placed, where it waits to
  // be reached. Answers whether it was.
  auto ReachedAlone(IntrusiveList<Schedulable>::BackInserter& woken) -> bool;

  // The same, placed into `woken_into`, the queue of the active region of its
  // region set, which asks nothing that calls out. Where it was not placed,
  // nothing of it changed, and the occurrence is told it as every other is.
  auto WakeIfBlocked(RegionQueue& woken_into) -> bool;

 private:
  std::variant<Reaction*, SourceFollower*> queued_;
};

// One place an observer watches: an observable, a join, a `wait fork`
// condition, a process's termination. It stands until its observer ends or is
// set to watch other places, so a wait whose places are fixed enrols on each
// once however often the execution stops there.
//
// One stands for every place every waiting process watches, so its size is a
// cost per place of the whole design; it is held to it below.
struct WaitMembership : IntrusiveListNode<WaitMembership> {
  Observer observer;

  DecidingAndThrough deciding_and_through;

  // When it was enrolled, as a count no earlier enrolment reached: a part's
  // waits, kept apart by edge, are told in this order. The order is the
  // tool's (LRM 4.7), so a count that wraps in a run long enough to enrol
  // four billion waits only tells some of them in another order.
  std::uint32_t enrolled_as = 0;

  // The edge of the least significant bit of the part it is enrolled on that
  // the wait is for (LRM 9.4.2), or any change of the part. A part keeps its
  // waits apart by it, so a change visits only those it can be an event for.
  // The write decides an edge from what the bit held before and after it, so a
  // wait on one is visited only where the bit made it, and its observation
  // compares nothing.
  support::EventEdge edge = support::EventEdge::kAnyChange;

  WritesTold told = WritesTold::kEach;

  // Whether being reached is all this decides for what it tells, and being
  // reached places that in a queue -- a reaction, or the update a follower
  // queues -- which is what nearly every occurrence meets. Each of those is
  // fixed once the membership is enrolled, so this is answered then, and an
  // occurrence asks it alone.
  bool woken_by_reaching = false;

  // Whether it is the last of the memberships a reaction's wait holds, which
  // lie in a row, so the reaction finds where they end by it rather than by a
  // count of its own, as a C string ends at its terminator.
  bool last_in_its_row = false;

  // What being reached alone places in a queue, where that is all it decides;
  // none otherwise.
  [[nodiscard]] auto WokenByReaching() const noexcept
      -> std::optional<QueuedByReaching> {
    using Queued = std::optional<QueuedByReaching>;
    if (!woken_by_reaching) {
      return std::nullopt;
    }
    return std::visit(
        Overloaded{
            [](Reaction* reaction) -> Queued {
              return QueuedByReaching(*reaction);
            },
            [](SourceFollower* follower) -> Queued {
              return QueuedByReaching(*follower);
            },
            [](WatchingAwaiter*) -> Queued { return std::nullopt; },
            [](SampledValue*) -> Queued { return std::nullopt; },
            [](ProgramThreads*) -> Queued { return std::nullopt; },
            [](PropertyEvaluation*) -> Queued { return std::nullopt; },
            [](DumpWatch*) -> Queued { return std::nullopt; },
            [](CallbackWatch*) -> Queued { return std::nullopt; }},
        observer.Get());
  }
};

static_assert(sizeof(WaitMembership) == 40);

// Whether the occurrence that reached `membership` is an event for its wait
// (LRM 9.4.2): of a wait on an edge, the write found the edge already and only
// the qualifier is still to read (LRM 9.4.2.3); of any other, its observation
// decides. Being reached decides where nothing else does.
[[nodiscard]] inline auto ReachingIsAnEvent(const WaitMembership& membership)
    -> bool {
  ArmedObservation* const deciding = membership.deciding_and_through.Deciding();
  if (deciding == nullptr) {
    return true;
  }
  return support::IsAnEdge(membership.edge) ? deciding->QualifierHolds()
                                            : deciding->Fires();
}

// Arms what decides `membership` where the wait begins, where it compares
// anything: a wait on an edge compares nothing of its own.
inline void ArmItsObservation(const WaitMembership& membership) {
  ArmedObservation* const deciding = membership.deciding_and_through.Deciding();
  if (deciding != nullptr && !support::IsAnEdge(membership.edge)) {
    deciding->Arm();
  }
}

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
// part of the place `watched` names: reached through what the place was
// reached through, and an event where what decides it for `watched` says so.
// Storage that belongs to nothing has no place to link it on.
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
// answers a stop as a C++ awaiter answers a `co_await`: handed what suspends,
// it places it, and so answers whether it suspends at all.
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
  // it executes, waits in a queue to run, or was stopped from outside. A
  // procedure's timing control waits only for what happens once it is reached
  // (LRM 9.4.2), so it asks afresh at its next stop; a continuous process is
  // sensitive while it executes too (LRM 4.9.1), so its wait keeps a change
  // made then.
  virtual void ReachedWhileNotWaiting() {
  }

  // Whether a change what waits here makes to what it waits on, as it
  // executes, runs it again: only a continuous process's wait keeps such a
  // change (LRM 4.9.1).
  [[nodiscard]] virtual auto RunsAgainOnAChangeItMakes() const -> bool;

  // The activation parked here, none where nothing is.
  [[nodiscard]] auto Parked() const -> Activation* {
    return parked_;
  }

 protected:
  explicit Awaiter(OnResuming on_resuming) : on_resuming_(on_resuming) {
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
// being reached. It owns its memberships, which stand for its whole life
// unless it is set to watch other places. Reaching one asks it whether the
// activation parked on it, if any, is woken -- so a change while the execution
// runs, or while it is stopped from outside, wakes nothing, and nothing has to
// be withdrawn for that to hold.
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
    if (!ReachingIsAnEvent(membership) || !Holds()) {
      return nullptr;
    }
    return parked;
  }

 protected:
  // An awaiter that watches up to `places` places, its memberships made here
  // all at once: how many is settled by what it is built from -- the list an
  // event control names, the branches of a fork -- or, for one whose places an
  // evaluation learns, is none until it is set to watch them.
  WatchingAwaiter(OnResuming on_resuming, std::size_t places);

  // Enrols on the place `trigger` watches, until this awaiter ends or is set
  // to watch other places.
  void EnrolOnLeaf(const Trigger& trigger);
  // The same, told of writes as `told` says.
  void EnrolOnLeaf(const Trigger& trigger, WritesTold told);

  // Enrols on `target`, which fires unconditionally, until this awaiter ends
  // or is set to watch other places.
  void EnrolOn(IntrusiveHList<WaitMembership>& target);

  // The memberships it is enrolled with.
  [[nodiscard]] auto Enrolled() const noexcept
      -> std::span<const WaitMembership> {
    return std::span{memberships_}.first(enrolled_);
  }

  // Sets it to watch other places: leaves every place enrolled on, each
  // membership as it was before any enrolment, and makes room for up to
  // `places` places to be enrolled on from here. The storage of the
  // memberships is kept, so a wait whose places an evaluation learns takes
  // storage only where more are watched than ever before.
  void WatchAfresh(std::size_t places);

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

  // One block, of as many as the awaiter is to watch, resized only while none
  // is enrolled, because the places enrolled on point at these.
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

// A body holds the wait of each timing control it reaches in its frame, as an
// object of the class of awaiter its construct builds, laid out at that
// class's own size, as a C++ awaiter is a temporary of the frame at its own
// type and a Rust future a field of its task. Each is built where it is held
// and never moves, since the places it enrols on point at it, and ending it
// ends every membership it made, on every way out of the scope holding it.
//
// The awaiter a wait built in `storage` is. Every class of awaiter derives
// from `Awaiter` alone, through classes deriving from nothing else, so the
// `Awaiter` is the primary base of every one and lies at the start of it (the
// Itanium C++ ABI, 2.4 II): code that knows only where a wait lies -- the
// execution backend's frame -- reaches its awaiter here.
[[nodiscard]] inline auto AwaiterAt(void* storage) -> Awaiter& {
  return *static_cast<Awaiter*>(storage);
}

// Parks `stopping`, the frame that reached `waited`, there, answering whether
// that frame must give up control. This is the one way a body stops to wait.
auto ParkAt(RuntimeEffects& services, Activation& stopping, Awaiter& waited)
    -> bool;

// The same, under the run the calling thread runs.
auto Park(Activation& stopping, Awaiter& waited) -> bool;

// Coming back from a stop -- at once or once woken -- is a point the
// execution regains control, where a target it is inside may have been
// disabled (LRM 9.6.2).
void RegainControl();

// The dual of parking: `activation` is runnable now, so it is parked on no
// awaiter and sits in no queue until its body stops again, and nothing it was
// waiting on can wake it a second time. Where the LRM counts resuming from the
// wait as a report flush point, the activation records that its resumption
// is one (LRM 12.4.2.1, 16.4.2).
void ConsumeWait(Activation* activation);

}  // namespace lyra::runtime

#include "lyra/runtime/wait.hpp"

#include <cstddef>
#include <memory>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/carried_drives.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/joined_reactions.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/support/region.hpp"

namespace lyra::runtime {

namespace {

// What an occurrence does with `observer`, which enrols now at a place reached
// and decided as `how` says. An awaiter is of whatever runs now, which says
// where it runs once woken.
auto WhenReachedOf(Observer observer, const DecidingAndThrough& how)
    -> WhenReached {
  return std::visit(
      Overloaded{
          [](const WatchingAwaiter*) {
            const Runner* const running = CurrentRuntime().RunningExecution();
            if (running == nullptr) {
              return WhenReached::kTold;
            }
            const ExecutionContext context = running->Context();
            return RegionWokenIn(context.wake, context.regions).has_value()
                       ? WhenReached::kTold
                       : WhenReached::kRunAtTheOccurrence;
          },
          [&](const Reaction* reaction) {
            if (!reaction->RegionWokenIn().has_value()) {
              return WhenReached::kRunAtTheOccurrence;
            }
            return how.Deciding() != nullptr ? WhenReached::kTold
                                             : WhenReached::kQueued;
          },
          [](const CallbackWatch*) { return WhenReached::kRunAtTheOccurrence; },
          [](const Fanout*) { return WhenReached::kQueued; },
          [](const ClockedEdge*) { return WhenReached::kQueued; },
          [](const ProgramThreads*) { return WhenReached::kTold; },
          [](const PropertyEvaluationAwaiter*) { return WhenReached::kTold; },
          [](const DumpWatch*) { return WhenReached::kTold; }},
      observer.Get());
}

}  // namespace

// A waiter run at the occurrence watching what a member names reads it before
// any drive gives it onward, so the name is kept apart from any other. It runs
// inside whatever changes the place, which is then to be one process of the
// source and not several run as one.
void EnrolOnPlace(
    WaitMembership& membership, Observer observer, WritesTold told,
    const Trigger& watched) {
  // Storage that belongs to nothing is never told of a write, so there is
  // nothing to enrol on.
  if (watched.observable == nullptr) {
    return;
  }
  membership.observer = observer;
  membership.told = told;
  membership.edge = watched.edge;
  membership.deciding_and_through.Hold(watched.observation, watched.through);
  membership.when_reached =
      WhenReachedOf(observer, membership.deciding_and_through);
  if (membership.RunsAtTheOccurrence()) {
    CurrentRuntime().AnotherDecides(
        *watched.observable, RunsApartBecause::kSomethingRunsAtTheChange);
  }
  watched.observable->Enrol(watched.part, membership);
  if (watched.through != nullptr && membership.RunsAtTheOccurrence()) {
    CurrentRuntime().Carried().Unshare(*watched.through);
  }
}

// The kind of what the word points at sits in its low bits, which every one
// of the three leaves clear.
static_assert(alignof(ArmedObservation) > 2);
static_assert(alignof(ErasedReference) > 2);

DecidingAndThrough::~DecidingAndThrough() {
  Release();
}

void DecidingAndThrough::Release() noexcept {
  switch (KindHeld()) {
    case Kind::kThrough:
      break;
    case Kind::kDeciding: {
      const Observation share =
          Observation::FromRaw(Address<ArmedObservation>());
      break;
    }
    case Kind::kBoth: {
      const std::unique_ptr<Both> both(Address<Both>());
      const Observation share = Observation::FromRaw(both->deciding);
      break;
    }
  }
  word_ = 0;
}

void DecidingAndThrough::Hold(
    Observation deciding, const ErasedReference* through) {
  Release();
  if (deciding.DecidesNothing()) {
    word_ = WordOf(through, Kind::kThrough);
    return;
  }
  ArmedObservation* const share = std::move(deciding).IntoRaw();
  if (through == nullptr) {
    word_ = WordOf(share, Kind::kDeciding);
    return;
  }
  word_ = WordOf(
      std::make_unique<Both>(Both{.deciding = share, .through = through})
          .release(),
      Kind::kBoth);
}

auto DecidingAndThrough::Deciding() const noexcept -> ArmedObservation* {
  switch (KindHeld()) {
    case Kind::kThrough:
      return nullptr;
    case Kind::kDeciding:
      return Address<ArmedObservation>();
    case Kind::kBoth:
      return Address<Both>()->deciding;
  }
  return nullptr;
}

auto DecidingAndThrough::Through() const noexcept -> const ErasedReference* {
  switch (KindHeld()) {
    case Kind::kThrough:
      return Address<const ErasedReference>();
    case Kind::kDeciding:
      return nullptr;
    case Kind::kBoth:
      return Address<Both>()->through;
  }
  return nullptr;
}

Awaiter::~Awaiter() = default;

auto Awaiter::RunsAgainOnAChangeItMakes() const -> bool {
  return false;
}

WatchingAwaiter::WatchingAwaiter(OnResuming on_resuming, std::size_t places)
    : Awaiter(on_resuming), memberships_(places) {
  if constexpr (kKeepsStatistics) {
    TheKeptWork().WaitBuilt(
        *this, AsRuntime(CurrentRuntime()).RunningProcedure());
  }
}

auto WatchingAwaiter::EndsWait(const WaitMembership& membership) -> bool {
  return ReachingIsAnEvent(membership);
}

void WatchingAwaiter::EnrolOnLeaf(const Trigger& trigger) {
  EnrolOnLeaf(trigger, WritesTold::kEach);
}

void WatchingAwaiter::EnrolOnLeaf(const Trigger& trigger, WritesTold told) {
  EnrolOnPlace(NextMembership(), Observer(this), told, trigger);
}

void WatchingAwaiter::EnrolOn(IntrusiveHList<WaitMembership>& target) {
  WaitMembership& membership = NextMembership();
  membership.observer = Observer(this);
  target.PushBack(membership);
}

void WatchingAwaiter::WatchAfresh(std::size_t places) {
  // Each membership enrolled on so far ends, which unlinks it, and a fresh one
  // takes its place: an enrolment states only some of what a membership holds,
  // so the rest is what a membership never enrolled holds, never what an
  // earlier enrolment left there.
  for (std::size_t i = 0; i < enrolled_; ++i) {
    std::destroy_at(&memberships_[i]);
    std::construct_at(&memberships_[i]);
  }
  enrolled_ = 0;
  // A membership never moves, so a block too small is replaced, which none
  // enrolled leaves free to do.
  if (places > memberships_.size()) {
    memberships_ = std::vector<WaitMembership>(places);
  }
}

auto WatchingAwaiter::NextMembership() -> WaitMembership& {
  if (enrolled_ == memberships_.size()) {
    throw InternalError(
        "Awaiter: an awaiter enrolled on more places than it was built to "
        "watch");
  }
  return memberships_[enrolled_++];
}

Stopping::Stopping(
    RuntimeEffects& effects, Schedulable& execution, RegionSet regions,
    ReachSinceWaitBegan reached) noexcept
    : effects_(&effects),
      execution_(&execution),
      regions_(regions),
      reached_(reached) {
}

void Stopping::CarriesOn() noexcept {
  placed_ = Placement::kCarriesOn;
}

void Stopping::UntilAnOccurrence() noexcept {
  placed_ = Placement::kUntilAnOccurrence;
}

void Stopping::LaterInThisTimeStep(RegionInSet region) {
  placed_ = Placement::kInAQueue;
  effects_->Schedule(effects_->Now(), regions_[region], execution_);
}

void Stopping::At(SimTime when) {
  if (when <= effects_->Now()) {
    CarriesOn();
    return;
  }
  placed_ = Placement::kInAQueue;
  effects_->ScheduleLater(when, regions_.active, execution_);
}

void Stopping::InRegion(support::Region region, SimTime when) {
  placed_ = Placement::kInAQueue;
  effects_->Schedule(when, region, execution_);
}

void Stopping::UnderAForeignCall() noexcept {
  placed_ = Placement::kUnderAForeignCall;
}

void StateAwaiter::Stop(Stopping& stopping) {
  if (Holds()) {
    stopping.CarriesOn();
  } else {
    stopping.UntilAnOccurrence();
  }
}

auto StateAwaiter::EndsWait(const WaitMembership& membership) -> bool {
  return WatchingAwaiter::EndsWait(membership) && Holds();
}

auto Park(Activation& stopping, Awaiter& waited) -> bool {
  return ParkAt(CurrentRuntime(), stopping, waited);
}

void RegainControl() {
  TakeDepartureIfDue(CurrentRuntime());
}

auto ParkAt(RuntimeEffects& services, Activation& stopping, Awaiter& waited)
    -> bool {
  Stopping placing(services, stopping, stopping.Context().regions);
  waited.Stop(placing);
  switch (placing.Placed()) {
    case Stopping::Placement::kCarriesOn:
      return false;
    case Stopping::Placement::kInAQueue:
    case Stopping::Placement::kUntilAnOccurrence:
      stopping.ParkOn(waited);
      return true;
    case Stopping::Placement::kUnderAForeignCall:
      return true;
  }
  return true;
}

void ConsumeWait(Activation* activation) {
  activation->Withdraw();
  // Whatever holds an awaiter keeps it while its activation is parked there --
  // a frame cannot leave its scope then -- so it is still there to ask; an
  // activation already made runnable is parked on none.
  if (activation->awaiter != nullptr &&
      activation->awaiter->IsReportFlushPoint()) {
    activation->resumes_at_flush_point = true;
  }
  activation->awaiter = nullptr;
}

}  // namespace lyra::runtime

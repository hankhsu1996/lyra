#include "lyra/runtime/wait.hpp"

#include <bit>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/carried_drives.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/source_follower.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/support/region.hpp"

namespace lyra::runtime {

namespace {

// Whether `observer`, enrolling now, runs at the occurrence it waits for,
// before whatever made it occur goes on: a callback from foreign code (LRM
// 38.36.1), or a reaction or an execution woken there, as a covergroup's
// clocking event samples it (LRM 19.3). The rest are woken into a queue, or
// read what a time slot settled on.
auto RunsAtTheOccurrence(RuntimeEffects& effects, Observer observer) -> bool {
  const auto woken_there = [](WakePlacement wake) {
    switch (wake) {
      case WakePlacement::kActiveRegion:
      case WakePlacement::kObservedRegion:
        return false;
      case WakePlacement::kAtTheOccurrence:
        return true;
    }
    std::unreachable();
  };
  return std::visit(
      Overloaded{
          [&](const WatchingAwaiter*) {
            const Runner* const running = effects.RunningExecution();
            return running != nullptr && woken_there(running->Context().wake);
          },
          [](const Reaction* reaction) { return !reaction->WokenIntoAQueue(); },
          [](const CallbackWatch*) { return true; },
          [](const SampledValue*) { return false; },
          [](const SourceFollower*) { return false; },
          [](const ProgramThreads*) { return false; },
          [](const PropertyEvaluation*) { return false; },
          [](const DumpWatch*) { return false; }},
      observer.Get());
}

}  // namespace

// A waiter run at the occurrence watching what a member names reads it before
// any drive gives it onward, so whatever shows the same storage through a drive
// of its own stops.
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
  membership.woken_by_reaching =
      membership.deciding_and_through.Deciding() == nullptr &&
      std::visit(
          Overloaded{
              [](const Reaction* reaction) {
                return reaction->WokenIntoAQueue();
              },
              [](const SourceFollower* follower) {
                return follower->WokenIntoAQueue();
              },
              [](const WatchingAwaiter*) { return false; },
              [](const SampledValue*) { return false; },
              [](const ProgramThreads*) { return false; },
              [](const PropertyEvaluation*) { return false; },
              [](const DumpWatch*) { return false; },
              [](const CallbackWatch*) { return false; }},
          observer.Get());
  watched.observable->Enrol(watched.part, membership);
  if (watched.through != nullptr && watched.through->member != nullptr) {
    RuntimeEffects& effects = current_runtime();
    if (RunsAtTheOccurrence(effects, observer)) {
      effects.Carried().WatchedAtTheOccurrence(*watched.through);
    }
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
    case kThrough:
      break;
    case kDeciding: {
      const Observation share =
          Observation::FromRaw(Address<ArmedObservation>());
      break;
    }
    case kBoth: {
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
    word_ = std::bit_cast<std::uintptr_t>(through) | kThrough;
    return;
  }
  ArmedObservation* const share = std::move(deciding).IntoRaw();
  if (through == nullptr) {
    word_ = std::bit_cast<std::uintptr_t>(share) | kDeciding;
    return;
  }
  word_ =
      std::bit_cast<std::uintptr_t>(
          std::make_unique<Both>(Both{.deciding = share, .through = through})
              .release()) |
      kBoth;
}

auto DecidingAndThrough::Deciding() const noexcept -> ArmedObservation* {
  switch (KindHeld()) {
    case kThrough:
      return nullptr;
    case kDeciding:
      return Address<ArmedObservation>();
    case kBoth:
      return Address<Both>()->deciding;
  }
  return nullptr;
}

auto DecidingAndThrough::Through() const noexcept -> const ErasedReference* {
  switch (KindHeld()) {
    case kThrough:
      return Address<const ErasedReference>();
    case kDeciding:
      return nullptr;
    case kBoth:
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

auto Park(Activation& stopping, Awaiter& waited) -> bool {
  return ParkAt(current_runtime(), stopping, waited);
}

void RegainControl() {
  TakeDepartureIfDue(current_runtime());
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

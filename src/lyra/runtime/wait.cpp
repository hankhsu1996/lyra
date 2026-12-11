#include "lyra/runtime/wait.hpp"

#include <cstddef>
#include <memory>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/support/region.hpp"

namespace lyra::runtime {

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
  membership.through = watched.through;
  membership.edge = watched.edge;
  membership.observation = watched.observation;
  Reaction* reaction = nullptr;
  if (Reaction* const* const alone = std::get_if<Reaction*>(&observer)) {
    reaction = *alone;
  } else if (const auto* grouped = std::get_if<GroupedReaction>(&observer)) {
    reaction = grouped->reaction;
  }
  membership.woken_by_reaching =
      reaction != nullptr &&
              reaction->WokenByReachingAlone(membership.observation)
          ? reaction
          : nullptr;
  watched.observable->Enrol(watched.part, membership);
}

Awaiter::~Awaiter() = default;

WatchingAwaiter::WatchingAwaiter(OnResuming on_resuming, std::size_t places)
    : Awaiter(on_resuming), memberships_(places) {
}

void WatchingAwaiter::EnrolOnLeaf(const Trigger& trigger) {
  EnrolOnLeafAs(this, WritesTold::kEach, trigger);
}

void WatchingAwaiter::EnrolOnLeafAs(
    Observer observer, WritesTold told, const Trigger& trigger) {
  EnrolOnPlace(NextMembership(), observer, told, trigger);
}

void WatchingAwaiter::ArmObservations() {
  for (std::size_t i = 0; i < enrolled_; ++i) {
    ArmItsObservation(memberships_[i]);
  }
}

void WatchingAwaiter::EnrolOn(IntrusiveList<WaitMembership>& target) {
  WaitMembership& membership = NextMembership();
  membership.observer = this;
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

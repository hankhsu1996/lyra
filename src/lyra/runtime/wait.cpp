#include "lyra/runtime/wait.hpp"

#include <cstddef>
#include <memory>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/time.hpp"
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
  membership.reads = watched.part.run;
  membership.observation = watched.observation;
  Reaction* const* const reaction = std::get_if<Reaction*>(&observer);
  membership.woken_by_reaching =
      reaction != nullptr &&
              (*reaction)->WokenByReachingAlone(membership.observation)
          ? *reaction
          : nullptr;
  watched.observable->Enrol(watched.part.path, membership);
}

Awaiter::Awaiter(OnResuming on_resuming, std::size_t places)
    : memberships_(places), on_resuming_(on_resuming) {
}

Awaiter::~Awaiter() = default;

void Awaiter::EnrolOnLeaf(const Trigger& trigger) {
  EnrolOnLeafAs(this, WritesTold::kEach, trigger);
}

void Awaiter::EnrolOnLeafAs(
    Observer observer, WritesTold told, const Trigger& trigger) {
  EnrolOnPlace(NextMembership(), observer, told, trigger);
}

void Awaiter::ArmObservations() {
  for (std::size_t i = 0; i < enrolled_; ++i) {
    const Observation& observation = memberships_[i].observation;
    if (!observation.DecidesNothing()) {
      observation.Arm();
    }
  }
}

void Awaiter::EnrolOn(IntrusiveList<WaitMembership>& target) {
  WaitMembership& membership = NextMembership();
  membership.observer = this;
  target.PushBack(membership);
}

auto Awaiter::NextMembership() -> WaitMembership& {
  if (enrolled_ == memberships_.size()) {
    throw InternalError(
        "Awaiter: an awaiter enrolled on more places than it was built to "
        "watch");
  }
  return memberships_[enrolled_++];
}

Stopping::Stopping(
    RuntimeEffects& effects, Schedulable& execution, RegionSet regions) noexcept
    : effects_(&effects), execution_(&execution), regions_(regions) {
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
  effects_->Schedule(when, regions_.active, execution_);
}

void Stopping::InRegion(support::Region region, SimTime when) {
  placed_ = Placement::kInAQueue;
  effects_->Schedule(when, region, execution_);
}

void StateAwaiter::Stop(Stopping& stopping) {
  if (Holds()) {
    stopping.CarriesOn();
  } else {
    stopping.UntilAnOccurrence();
  }
}

Wait::~Wait() {
  End();
}

void Wait::End() noexcept {
  if (awaiter_ != nullptr) {
    std::destroy_at(awaiter_);
    awaiter_ = nullptr;
  }
}

auto ParkAt(RuntimeEffects& services, Wait* wait) -> bool {
  Runner* const running = services.RunningExecution();
  Activation* const leaf = running != nullptr ? running->Leaf() : nullptr;
  if (leaf == nullptr) [[unlikely]] {
    throw InternalError(
        "ParkAt: a stop was made where nothing that can stop is running -- "
        "please report this as a bug");
  }
  Awaiter& awaiter = wait->Awaited();
  Stopping stopping(services, *leaf, leaf->Context().regions);
  awaiter.Stop(stopping);
  if (stopping.Stopped()) {
    leaf->ParkOn(awaiter);
  }
  return stopping.Stopped();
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

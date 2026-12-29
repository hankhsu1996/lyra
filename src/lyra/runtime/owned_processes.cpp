#include "lyra/runtime/owned_processes.hpp"

#include <memory>
#include <utility>
#include <vector>

#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"

namespace lyra::runtime {

OwnedProcesses::~OwnedProcesses() {
  // What a process started is taken over before the process goes, so a lineage
  // of any depth goes in this one loop rather than each from within the last.
  while (OwnedPlace* const place = PopFirst()) {
    TakeOver(place->process->children_);
    place->process->owned_by_ = nullptr;
    const std::shared_ptr<RuntimeProcess> last = std::move(place->held);
  }
}

auto OwnedProcesses::PopFirst() noexcept -> OwnedPlace* {
  for (IntrusiveHList<OwnedPlace>* const places :
       {&started_, &inherited_, &ended_}) {
    if (OwnedPlace* const place = places->PopFront()) {
      return place;
    }
  }
  return nullptr;
}

void OwnedProcesses::Adopt(std::shared_ptr<RuntimeProcess> process) {
  RuntimeProcess& adopted = *process;
  adopted.owned_by_ = this;
  adopted.owned_place_.held = std::move(process);
  started_.PushBack(adopted.owned_place_);
}

void OwnedProcesses::TakeOver(OwnedProcesses& gone) noexcept {
  const auto take = [this](
                        IntrusiveHList<OwnedPlace>& from,
                        IntrusiveHList<OwnedPlace>& into) {
    from.ForEach(
        [this](OwnedPlace& place) { place.process->owned_by_ = this; });
    into.Append(from);
  };
  take(gone.started_, inherited_);
  take(gone.inherited_, inherited_);
  take(gone.ended_, ended_);
}

void OwnedProcesses::Ended(RuntimeProcess& process, RuntimeEffects& effects) {
  const bool all_had_ended = AllEnded();
  process.LeaveOwner();
  process.owned_place_.held.reset();
  if (!process.children_.Empty()) {
    process.owned_by_ = this;
    ended_.PushBack(process.owned_place_);
  }
  if (!all_had_ended && AllEnded()) {
    effects.WakeParkedOn(all_ended_);
  }
}

void OwnedProcesses::EndAll(RuntimeEffects& effects) {
  std::vector<std::shared_ptr<RuntimeProcess>> reached;
  AppendTo(reached);
  RuntimeProcess::KillWithDescendants(std::move(reached), effects);
}

void OwnedProcesses::AppendTo(
    std::vector<std::shared_ptr<RuntimeProcess>>& reached) {
  for (IntrusiveHList<OwnedPlace>* const places :
       {&ended_, &inherited_, &started_}) {
    places->ForEach([&reached](OwnedPlace& place) {
      reached.push_back(place.process->Shared());
    });
  }
}

}  // namespace lyra::runtime

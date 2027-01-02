#include "lyra/runtime/schedulable.hpp"

#include <utility>

#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/carried_drives.hpp"
#include "lyra/runtime/clocked_processes.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/fanout.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"

namespace lyra::runtime {

Schedulable::Schedulable(SchedulableKind kind) : kind_(kind) {
}

// One made later at the same address is another, which has not run in the
// region's execution under way.
Schedulable::~Schedulable() {
  if constexpr (kKeepsStatistics) {
    TheKeptWork().last_ran_in.erase(this);
  }
}

auto Schedulable::Procedure() const -> ProcedureRef {
  switch (kind_) {
    case SchedulableKind::kActivation:
      return static_cast<const Activation&>(*this).Procedure();
    case SchedulableKind::kReaction:
      return static_cast<const Reaction&>(*this).Procedure();
    case SchedulableKind::kCarriedDrives:
    case SchedulableKind::kFanout:
    case SchedulableKind::kClockedEdge:
      return ProcedureRef(kNoProcedure);
  }
  std::unreachable();
}

auto Schedulable::Context() const -> ExecutionContext {
  switch (kind_) {
    case SchedulableKind::kActivation:
      return static_cast<const Activation&>(*this).Context();
    case SchedulableKind::kReaction:
      return static_cast<const Reaction&>(*this).Context();
    case SchedulableKind::kCarriedDrives:
    case SchedulableKind::kFanout:
    case SchedulableKind::kClockedEdge:
      return ExecutionContext::OfTheRun();
  }
  std::unreachable();
}

auto Schedulable::RunQueued(RuntimeEffects& effects) -> bool {
  switch (kind_) {
    case SchedulableKind::kActivation:
      return static_cast<Activation&>(*this).RunQueued(effects);
    case SchedulableKind::kReaction:
      return static_cast<Reaction&>(*this).RunQueued(effects);
    case SchedulableKind::kCarriedDrives:
      return static_cast<CarriedDrives&>(*this).RunQueued(effects);
    case SchedulableKind::kFanout:
      return static_cast<Fanout&>(*this).RunQueued(effects);
    case SchedulableKind::kClockedEdge:
      return static_cast<ClockedEdge&>(*this).RunQueued(effects);
  }
  std::unreachable();
}

void Schedulable::RunAtTheOccurrence(RuntimeEffects& effects) {
  if (!RunQueued(effects) || effects.TryRunning() == nullptr) {
    return;
  }
  RecordRunningEndedTheRun(effects);
  RaiseUnclaimableEffect();
}

void Schedulable::Queue(IntrusiveList<Schedulable>& queue) noexcept {
  Unlink();
  queue.PushBack(*this);
}

void Schedulable::QueueBefore(Schedulable& at) noexcept {
  IntrusiveList<Schedulable>::InsertBefore(at, *this);
}

}  // namespace lyra::runtime

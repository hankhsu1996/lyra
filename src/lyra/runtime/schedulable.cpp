#include "lyra/runtime/schedulable.hpp"

#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/runtime_effects.hpp"

namespace lyra::runtime {

Schedulable::Schedulable() {
  queued.scheduled = this;
}

// One made later at the same address is another, which has not run in the
// region's execution under way.
Schedulable::~Schedulable() {
  if constexpr (kKeepsStatistics) {
    TheKeptWork().ran_in_execution.erase(this);
  }
}

void Schedulable::RunAtTheOccurrence(RuntimeEffects& effects) {
  if (!RunQueued(effects) || effects.TryRunning() == nullptr) {
    return;
  }
  RecordRunningEndedTheRun(effects);
  RaiseUnclaimableEffect();
}

void Schedulable::Queue(IntrusiveList<QueuePlace>& queue) noexcept {
  queued.Unlink();
  queue.PushBack(queued);
}

}  // namespace lyra::runtime

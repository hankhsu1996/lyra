#include "lyra/runtime/source_follower.hpp"

#include <utility>

#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

SourceFollower::SourceFollower(
    const ErasedReference& source, OwnedCall changed, WrittenStorage gives)
    : changed_(std::move(changed)), gives_(gives) {
  Trigger watched(WatchedPlace{source.ReportsTo()}, Observation{}, {}, 0, 0);
  watched.through = &source;
  watched.part.path = source.path;
  EnrolOnPlace(membership_, this, WritesTold::kEach, watched);
}

SourceFollower::~SourceFollower() = default;

void SourceFollower::Reached() {
  changed_();
}

}  // namespace lyra::runtime

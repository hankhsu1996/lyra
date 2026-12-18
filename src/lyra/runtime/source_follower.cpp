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
  Trigger watched = Trigger::OfWhole(WatchedPlace{source.ReportsTo()});
  watched.through = &source;
  watched.part.path = source.path;
  EnrolOnPlace(membership_, Observer(this), WritesTold::kEach, watched);
}

SourceFollower::~SourceFollower() = default;

void SourceFollower::Follow() {
  changed_();
}

}  // namespace lyra::runtime

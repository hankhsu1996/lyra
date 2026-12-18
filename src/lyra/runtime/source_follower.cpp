#include "lyra/runtime/source_follower.hpp"

#include <utility>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

SourceFollower::SourceFollower(
    const ErasedReference& source, Response response, WrittenStorage gives)
    : response_(std::move(response)), gives_(gives) {
  Trigger watched = Trigger::OfWhole(WatchedPlace{source.ReportsTo()});
  watched.through = &source;
  watched.part.path = source.path;
  EnrolOnPlace(membership_, Observer(this), WritesTold::kEach, watched);
}

SourceFollower::~SourceFollower() = default;

// An execution already queued takes what the place holds when it runs, so a
// change finding it queued places nothing more.
void SourceFollower::Reached(RuntimeEffects& effects) {
  std::visit(
      Overloaded{
          [&](const OwnedCall&) { effects.FollowAtTheOccurrence(*this); },
          [&](Schedulable* queued) {
            if (!queued->Linked()) {
              const ExecutionContext context = queued->Context();
              effects.PlaceWoken(*queued, context.wake, context.regions);
            }
          }},
      response_);
}

void SourceFollower::Follow() {
  std::visit(
      Overloaded{
          [](OwnedCall& changed) { changed(); },
          [](Schedulable*) {
            throw InternalError(
                "SourceFollower: a follower that queues an update was asked "
                "to follow at the occurrence");
          }},
      response_);
}

}  // namespace lyra::runtime

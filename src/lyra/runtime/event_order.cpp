#include "lyra/runtime/event_order.hpp"

#include <algorithm>
#include <cstddef>
#include <span>
#include <vector>

#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/synchronization_object.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/value/object_ref.hpp"

namespace lyra::runtime {

EventOrderAwaiter::EventOrderAwaiter(
    RuntimeEffects& runtime, std::span<const value::ObjectRef> events)
    : WatchingAwaiter(OnResuming::kFlushesPendingReports, events.size()),
      runtime_(&runtime),
      events_(events.begin(), events.end()) {
  std::vector<const Observable*> enrolled_on;
  enrolled_on.reserve(events_.size());
  membership_of_event_.reserve(events_.size());
  for (const value::ObjectRef& event : events_) {
    const WatchedPlace place = EventReportsTo(event);
    const Observable* const source = place.ReportedTo();
    const auto same = std::ranges::find(enrolled_on, source);
    membership_of_event_.push_back(
        static_cast<std::size_t>(same - enrolled_on.begin()));
    if (same == enrolled_on.end()) {
      enrolled_on.push_back(source);
      EnrolOnLeaf(Trigger::OfWhole(place));
    }
  }
}

EventOrderAwaiter::~EventOrderAwaiter() = default;

void EventOrderAwaiter::Stop(Stopping& stopping) {
  if (passed_ == 0 &&
      EventTriggered(events_.front(), *runtime_, nullptr).IsTruthy()) {
    passed_ = 1;
  }
  if (Succeeded()) {
    stopping.CarriesOn();
  } else {
    stopping.UntilAnOccurrence();
  }
}

auto EventOrderAwaiter::Succeeded() const -> bool {
  return passed_ == events_.size();
}

auto EventOrderAwaiter::EndsWait(const WaitMembership& membership) -> bool {
  const auto reached =
      static_cast<std::size_t>(&membership - Enrolled().data());
  if (membership_of_event_[passed_] == reached) {
    ++passed_;
    return Succeeded();
  }
  return std::ranges::contains(
      std::span(membership_of_event_).subspan(passed_), reached);
}

auto WaitOnEventOrder(
    RuntimeEffects& runtime, std::span<const value::ObjectRef> events)
    -> EventOrderAwaiter {
  return EventOrderAwaiter{runtime, events};
}

}  // namespace lyra::runtime

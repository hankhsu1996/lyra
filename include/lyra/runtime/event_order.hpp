#pragma once

#include <cstddef>
#include <span>
#include <vector>

#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/value/object_ref.hpp"

namespace lyra::runtime {

// LRM 15.5.4 `wait_order`: a wait for a list of events to be triggered from
// first to last. It ends once all have been, or once one still to come is
// triggered ahead of its turn. One already passed may be triggered again.
//
// Each trigger is judged as it happens, since a process may trigger several
// events before the one waiting here runs again, and by then their order could
// no longer be told.
class EventOrderAwaiter final : public WatchingAwaiter {
 public:
  // Holds a share of the object each of `events` names, so an assignment to an
  // event afterwards reaches only a later wait (LRM 15.5.5.1). One naming no
  // object is never triggered, one of the outcomes LRM 15.5.5.2 leaves open.
  EventOrderAwaiter(
      RuntimeEffects& runtime, std::span<const value::ObjectRef> events);
  EventOrderAwaiter(const EventOrderAwaiter&) = delete;
  auto operator=(const EventOrderAwaiter&) -> EventOrderAwaiter& = delete;
  EventOrderAwaiter(EventOrderAwaiter&&) = delete;
  auto operator=(EventOrderAwaiter&&) -> EventOrderAwaiter& = delete;
  ~EventOrderAwaiter() override;

  // The first event, and no other, may be passed by having been triggered
  // earlier in this time step. That is a state, so it is asked again where a
  // suspended process is resumed (LRM 9.7).
  void Stop(Stopping& stopping) override;

  // Whether every event was triggered in its turn, asked once the wait is over.
  [[nodiscard]] auto Succeeded() const -> bool;

 private:
  [[nodiscard]] auto EndsWait(const WaitMembership& membership)
      -> bool override;

  RuntimeEffects* runtime_;
  std::vector<value::ObjectRef> events_;
  // The place, among the memberships enrolled, of the one each event is heard
  // through. An event listed twice, or named by two variables, is heard through
  // one, so one trigger of it passes one place in the list.
  std::vector<std::size_t> membership_of_event_;
  // How many events have been triggered in their turn.
  std::size_t passed_ = 0;
};

auto WaitOnEventOrder(
    RuntimeEffects& runtime, std::span<const value::ObjectRef> events)
    -> EventOrderAwaiter;

}  // namespace lyra::runtime

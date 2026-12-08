#include "lyra/runtime/event_queue.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <gtest/gtest.h>
#include <map>
#include <optional>
#include <ranges>
#include <vector>

#include "lyra/base/time.hpp"
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/time_slot.hpp"
#include "lyra/runtime/timer.hpp"
#include "lyra/support/region.hpp"

namespace {

using lyra::SimTime;
using lyra::runtime::EffectStorage;
using lyra::runtime::EventQueue;
using lyra::runtime::Timer;
using lyra::runtime::TimeSlot;
using lyra::support::Region;

// A later slot holds an event while a timer sits in one of its regions, and
// holds it no longer once the timer is taken back, as a delayed propagation
// is when the value it carries changes before it propagates (LRM 10.3.3).
void PlaceIn(TimeSlot& slot, Timer& timer) {
  slot[Region::kActive].Place(timer);
}

// Times spread over the whole range a time can take, so the branches split on
// high bits and low ones alike, each named more than once.
auto SpreadTimes() -> std::vector<SimTime> {
  std::vector<SimTime> times;
  std::uint64_t state = 0x9e3779b97f4a7c15U;
  for (int count = 0; count < 500; ++count) {
    state ^= state << 13U;
    state ^= state >> 7U;
    state ^= state << 17U;
    const SimTime time = count % 3 == 0 ? state : (state & 0xffffU) + 1;
    times.push_back(time == 0 ? 1 : time);
    times.push_back(times.back());
  }
  return times;
}

// LRM 4.5: time moves to the earliest later slot holding events, so the later
// times are reached in order, each once, a time named twice reaching the one
// slot, whose events then become the current slot's. The current slot is one
// object for the whole run, so a queue of it kept by whoever places a wake
// stays the queue of the time that is current.
TEST(EventQueueTest, ReachesEachLaterTimeOnceInOrder) {
  EffectStorage storage;
  EventQueue queue(storage);
  EXPECT_FALSE(queue.MoveToEarliest().has_value());
  const TimeSlot* const current = &queue.Current();

  std::deque<Timer> timers;
  std::map<SimTime, Timer*> event_at;
  for (const SimTime time : SpreadTimes()) {
    TimeSlot& slot = queue.Later(time);
    if (!event_at.contains(time)) {
      Timer& timer = timers.emplace_back();
      PlaceIn(slot, timer);
      event_at.emplace(time, &timer);
    } else {
      EXPECT_FALSE(slot.Empty());
    }
  }
  const auto keys = std::views::keys(event_at);
  const std::vector<SimTime> named(keys.begin(), keys.end());
  EXPECT_EQ(queue.LaterTimesHolding(), named);
  EXPECT_EQ(queue.LaterSlotsHeld(), named.size());

  std::vector<SimTime> reached;
  while (const std::optional<SimTime> now = queue.MoveToEarliest()) {
    reached.push_back(*now);
    EXPECT_EQ(&queue.Current(), current);
    EXPECT_FALSE(queue.Current().Empty());
    event_at.at(*now)->Unlink();
    EXPECT_TRUE(queue.Current().Empty());
  }
  EXPECT_EQ(reached, named);
  EXPECT_EQ(queue.LaterSlotsHeld(), std::size_t{0});
}

// A later slot whose every event was taken back holds nothing for time to
// reach, so time passes over it, and once twice as many later slots are held
// as after the last look, every one left so is let go. An event far ahead
// taken back on every step -- what changing the value a long delay carries
// does to the propagation pending -- therefore holds no more slots the longer
// it goes.
TEST(EventQueueTest, LetsGoOfLaterSlotsLeftHoldingNothing) {
  EffectStorage storage;
  EventQueue queue(storage);
  SimTime now = 0;
  std::size_t most_held = 0;
  for (int transaction = 0; transaction < 100000; ++transaction) {
    Timer far_ahead;
    PlaceIn(queue.Later(now + 1000000), far_ahead);
    Timer next;
    PlaceIn(queue.Later(now + 10), next);
    far_ahead.Unlink();
    const std::optional<SimTime> reached = queue.MoveToEarliest();
    ASSERT_EQ(reached, now + 10);
    now = *reached;
    next.Unlink();
    most_held = std::max(most_held, queue.LaterSlotsHeld());
  }
  EXPECT_LE(most_held, std::size_t{256});

  Timer taken_back;
  PlaceIn(queue.Later(now + 5), taken_back);
  taken_back.Unlink();
  Timer kept;
  PlaceIn(queue.Later(now + 7), kept);
  EXPECT_EQ(queue.LaterTimesHolding(), std::vector<SimTime>{now + 7});
  EXPECT_EQ(queue.MoveToEarliest(), now + 7);
  kept.Unlink();
}

}  // namespace

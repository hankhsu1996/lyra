#pragma once

#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <optional>
#include <utility>

#include "lyra/runtime/deferred_effects.hpp"
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/timer.hpp"
#include "lyra/support/region.hpp"

namespace lyra::runtime {

// What one region of one time slot holds pending, in the three kinds an event
// can be. Processes of one region may run in any order (LRM 4.7), and
// nonblocking updates run in the order they were placed (LRM 4.6), so each
// kind is kept in the container that suits it: an execution -- an activation
// or a reaction -- and a timer are each reached through the place in a
// queue it owns, which is what keeps taking a queued one off a constant-time
// unlink, and a deferred effect is made in the run's effect storage and held
// in order until the region runs.
//
// Whatever is placed here marks the region in its slot as holding work, which
// is how the slot finds the regions with work without looking at the rest.
class RegionQueue {
 public:
  RegionQueue(
      EffectStorage& storage, std::uint32_t& occupied, std::uint32_t bit)
      : effects_(storage), occupied_(&occupied), bit_(bit) {
  }
  RegionQueue(const RegionQueue&) = delete;
  auto operator=(const RegionQueue&) -> RegionQueue& = delete;
  RegionQueue(RegionQueue&&) = delete;
  auto operator=(RegionQueue&&) -> RegionQueue& = delete;
  ~RegionQueue() = default;

  [[nodiscard]] auto Empty() const noexcept -> bool {
    return executions_.Empty() && timers_.Empty() && effects_.Empty();
  }

  // Places the execution `place` belongs to here, to run when the region does,
  // taking it out of whatever queue it sat in.
  void Place(QueuePlace& place) noexcept {
    place.Unlink();
    executions_.PushBack(place);
    Occupy();
  }
  // Places a timer here, to fire when the region runs.
  void Place(TimerPlace& place) noexcept {
    place.Unlink();
    timers_.PushBack(place);
    Occupy();
  }
  // What places executions here one after another, each in no queue, as long
  // as it stands. The region is marked as it is handed out, which holds until
  // the executions are placed because only the engine forgets a mark.
  [[nodiscard]] auto PlaceInOrder() noexcept
      -> IntrusiveList<QueuePlace>::BackInserter {
    Occupy();
    return IntrusiveList<QueuePlace>::BackInserter(executions_);
  }
  // Places every execution, or every timer, `others` holds here, in order,
  // leaving `others` empty.
  void PlaceAll(IntrusiveList<QueuePlace>& others) noexcept {
    executions_.Append(others);
    Occupy();
  }
  void PlaceAll(IntrusiveList<TimerPlace>& others) noexcept {
    timers_.Append(others);
    Occupy();
  }
  // Where a deferred effect is kept to run when the region does, asked by
  // whoever is about to keep one there. The region is marked as this is
  // handed out, before the effect is kept; the mark holds until then because
  // only the engine forgets one, between two passes, where no statement is
  // part way through keeping an effect.
  [[nodiscard]] auto EffectsToKeep() noexcept -> DeferredEffects& {
    Occupy();
    return effects_;
  }

  // The executions placed here, in the order they were placed: what a pass of
  // a region run until it is empty runs from, and what a pass of any other
  // takes whole as it begins.
  auto Executions() noexcept -> IntrusiveList<QueuePlace>& {
    return executions_;
  }
  // Takes every timer and every deferred effect the region holds as it runs,
  // onto the back of `into`, so those placed while they run are the next
  // pass's.
  void TakeTimers(IntrusiveList<TimerPlace>& into) noexcept {
    into.Append(timers_);
  }
  void TakeEffects(DeferredEffects& into) {
    into.Append(effects_);
  }

  // Moves everything `other` holds onto the back of this queue, each kind in
  // the order it was placed (LRM 4.6), leaving `other` empty.
  void Append(RegionQueue& other) {
    executions_.Append(other.executions_);
    timers_.Append(other.timers_);
    effects_.Append(other.effects_);
    Occupy();
  }

 private:
  void Occupy() noexcept {
    *occupied_ |= bit_;
  }

  IntrusiveList<QueuePlace> executions_;
  IntrusiveList<TimerPlace> timers_;
  DeferredEffects effects_;
  std::uint32_t* occupied_;
  std::uint32_t bit_;
};

// What the region pass running now holds of its slot, held apart from the
// region it came out of, which meanwhile collects what the pass places there
// and does not run itself. It is still the slot's (LRM 4.5), so whoever asks
// what the slot holds while a pass runs asks this too, and asks it whole.
struct PassHoldings {
  explicit PassHoldings(EffectStorage& storage)
      : effects(storage), at_end(storage) {
  }

  [[nodiscard]] auto Empty() const noexcept -> bool {
    return executions.Empty() && held_for_next_pass.Empty() && timers.Empty() &&
           effects.Empty() && at_end.Empty();
  }

  // The region's executions, where LRM 4.5 moves its events as a whole.
  IntrusiveList<QueuePlace> executions;
  // What a checked pass of a region run until it is empty met again after it
  // had run, which the region's next pass runs.
  IntrusiveList<QueuePlace> held_for_next_pass;
  // The region's timers and deferred effects, taken as the pass begins.
  IntrusiveList<TimerPlace> timers;
  DeferredEffects effects;
  // What runs once the pass has run all it held.
  DeferredEffects at_end;
};

// One time slot: what each of its regions has pending. The regions are indexed
// rather than separately named because LRM 4.5 iterates them -- its inner loop
// asks for the first nonempty region of a range -- and the slot keeps one bit
// per region saying it may hold work, so that question costs the regions that
// do rather than the regions there are, as a timer wheel keeps which of its
// slots are occupied.
class TimeSlot {
 public:
  explicit TimeSlot(EffectStorage& storage)
      : regions_(
            RegionsOver<std::make_index_sequence<support::kRegionCount>>::Make(
                storage, occupied_)) {
  }
  TimeSlot(const TimeSlot&) = delete;
  auto operator=(const TimeSlot&) -> TimeSlot& = delete;
  TimeSlot(TimeSlot&&) = delete;
  auto operator=(TimeSlot&&) -> TimeSlot& = delete;
  ~TimeSlot() = default;

  auto operator[](support::Region region) -> RegionQueue& {
    return regions_.at(static_cast<std::size_t>(region));
  }

  // The earliest region from `first` to `last` holding work, for whoever only
  // asks.
  [[nodiscard]] auto FirstHolding(support::Region first, support::Region last)
      const -> std::optional<support::Region> {
    std::uint32_t candidates = occupied_ & Between(first, last);
    while (candidates != 0) {
      const auto index = static_cast<std::size_t>(std::countr_zero(candidates));
      if (!regions_.at(index).Empty()) {
        return static_cast<support::Region>(index);
      }
      candidates &= candidates - 1U;
    }
    return std::nullopt;
  }

  // The same for the engine choosing what runs next, which forgets the mark of
  // every region it passed over: each had what it held run or taken off, and
  // the engine asks between two passes, where nothing is part way through
  // being placed.
  auto FirstPending(support::Region first, support::Region last)
      -> std::optional<support::Region> {
    const std::optional<support::Region> found = FirstHolding(first, last);
    const support::Region passed_up_to = found.value_or(last);
    std::uint32_t passed = Between(first, passed_up_to);
    if (found.has_value()) {
      passed &= ~Bit(*found);
    }
    occupied_ &= ~passed;
    return found;
  }

  [[nodiscard]] auto Empty() const noexcept -> bool {
    return !FirstHolding(
                support::Region::kPreponed, support::Region::kPostponed)
                .has_value();
  }

  // Makes every event of a later slot this one's, when time reaches it,
  // leaving that slot empty.
  void Append(TimeSlot& other) {
    std::uint32_t moving = other.occupied_;
    while (moving != 0) {
      const auto index = static_cast<std::size_t>(std::countr_zero(moving));
      regions_.at(index).Append(other.regions_.at(index));
      moving &= moving - 1U;
    }
    other.occupied_ = 0;
  }

 private:
  // The queue of each region, made in place, each marking its own bit.
  template <class Indices>
  struct RegionsOver;
  template <std::size_t... Index>
  struct RegionsOver<std::index_sequence<Index...>> {
    static auto Make(EffectStorage& storage, std::uint32_t& occupied)
        -> std::array<RegionQueue, support::kRegionCount> {
      return {RegionQueue(storage, occupied, 1U << Index)...};
    }
  };

  [[nodiscard]] static auto Bit(support::Region region) -> std::uint32_t {
    return 1U << static_cast<std::uint32_t>(region);
  }
  // The bits of every region from `first` to `last`.
  [[nodiscard]] static auto Between(support::Region first, support::Region last)
      -> std::uint32_t {
    return ((Bit(last) << 1U) - 1U) & ~(Bit(first) - 1U);
  }

  // Which regions may hold work, a bit each: set by whatever places work in
  // one, and cleared once the engine finds a region empty. A bit standing for
  // a region that turned out empty costs one look, so taking a queued process
  // off -- which knows no slot -- leaves its bit as it is.
  std::uint32_t occupied_ = 0;
  static_assert(
      support::kRegionCount <= std::numeric_limits<std::uint32_t>::digits);
  std::array<RegionQueue, support::kRegionCount> regions_;
};

}  // namespace lyra::runtime

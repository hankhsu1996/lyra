#include "lyra/runtime/demanded_waits.hpp"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <ranges>
#include <span>
#include <vector>

#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/read_set.hpp"

namespace lyra::runtime {

namespace {

auto PlaceOf(const Trigger& trigger) -> WatchedPlace {
  return trigger.through != nullptr ? WatchedPlace::Through(*trigger.through)
                                    : WatchedPlace(trigger.observable);
}

// Whether `place` is all of a variable that tells its changes.
auto IsAllOfAVariable(const WatchedPlace& place) -> bool {
  return place.ReportedTo() != nullptr && place.Path().IsWhole();
}

// Whether `trigger`, enrolled as `membership`, waits for any change of all of
// what its place names and for nothing else.
auto WaitsForAnyChangeOfAll(
    const Trigger& trigger, const WaitMembership& membership) -> bool {
  return Observable::IsReachedAlone(membership) &&
         !support::IsAnEdge(trigger.edge) && !trigger.part.run.has_value() &&
         trigger.part.path == PlaceOf(trigger).Path();
}

}  // namespace

DemandedWaits::DemandedWaits(
    Reaction& reaction, std::span<const Trigger> triggers,
    std::span<WaitMembership> watched, std::span<const WatchedPlace> outputs)
    : reaction_(&reaction), told_of_outputs_(outputs.size()) {
  for (auto&& [trigger, membership] : std::views::zip(triggers, watched)) {
    if (WaitsForAnyChangeOfAll(trigger, membership)) {
      inputs_.push_back({.place = PlaceOf(trigger), .membership = &membership});
    }
  }
  outputs_.reserve(outputs.size());
  for (auto&& [place, membership] :
       std::views::zip(outputs, told_of_outputs_)) {
    // Enrolled once and taken off again, so that it holds from here on what
    // enrolling it later needs.
    membership.reads = support::ReadSet::None();
    EnrolOnPlace(
        membership, Observer(&reaction), WritesTold::kEach,
        Trigger::OfWhole(place));
    membership.Unlink();
    outputs_.push_back({.place = place, .membership = &membership});
  }
}

void DemandedWaits::EnrolOnTheWhole(const OnPlace& waiting) {
  waiting.place.ReportedTo()->Enrol(
      VariablePart{.path = waiting.place.Path(), .run = std::nullopt},
      *waiting.membership);
}

auto DemandedWaits::MayLeave(const OnPlace& input) const -> bool {
  return IsAllOfAVariable(input.place) &&
         std::ranges::all_of(outputs_, IsAllOfAVariable, &OnPlace::place);
}

void DemandedWaits::BeToldOfOutputs() {
  std::ranges::for_each(outputs_, EnrolOnTheWhole);
}

void DemandedWaits::StopBeingToldOfOutputs() {
  for (const OnPlace& output : outputs_) {
    output.membership->Unlink();
  }
}

auto DemandedWaits::WaitFor(support::ReadSet demanded) -> bool {
  const bool was_away = Linked();
  bool away = false;
  for (const OnPlace& input : inputs_) {
    WaitMembership& membership = *input.membership;
    const bool reached = membership.reached_since_asked;
    membership.reached_since_asked = false;
    const bool is_demanded = membership.reads.Meets(demanded);
    if (!membership.Linked()) {
      if (is_demanded) {
        EnrolOnTheWhole(input);
      } else {
        away = true;
      }
    } else if (reached && !is_demanded && MayLeave(input)) {
      membership.Unlink();
      away = true;
    }
  }
  if (away && !was_away) {
    BeToldOfOutputs();
  } else if (was_away && !away) {
    StopBeingToldOfOutputs();
  }
  return away;
}

void DemandedWaits::BeginWaitingForEvery(
    std::uint8_t wasted, std::uint64_t told) {
  stretch_began_ = {.runs = wasted, .told = told};
}

void DemandedWaits::BeginBeingAway(std::uint8_t wasted, std::uint64_t told) {
  waiting_for_every_ = {
      .runs = wasted - stretch_began_.runs, .told = told - stretch_began_.told};
  wasted_while_away_ = 0;
  stretch_began_ = {.runs = wasted, .told = told};
}

auto DemandedWaits::PaysAfterWastedRun(std::uint64_t told) -> bool {
  constexpr std::uint64_t kRunsAnAskedRunCosts = 1 + kRunsAskingCosts;
  // One such run gives no rate.
  constexpr std::uint64_t kFewestThatGiveARate = 2;
  ++wasted_while_away_;
  return wasted_while_away_ < kFewestThatGiveARate ||
         wasted_while_away_ * kRunsAnAskedRunCosts * waiting_for_every_.told <=
             waiting_for_every_.runs * (told - stretch_began_.told);
}

void DemandedWaits::WaitForEveryInput() {
  StopBeingToldOfOutputs();
  for (const OnPlace& input : inputs_) {
    if (!input.membership->Linked()) {
      EnrolOnTheWhole(input);
    }
  }
}

}  // namespace lyra::runtime

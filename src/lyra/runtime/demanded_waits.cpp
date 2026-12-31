#include "lyra/runtime/demanded_waits.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/access_report.hpp"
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

// Whether `trigger`, enrolled as `membership`, waits for any change of all of
// what its place names and for nothing else.
auto WaitsForAnyChangeOfAll(
    const Trigger& trigger, const WaitMembership& membership) -> bool {
  return Observable::IsPlacedByBeingTold(membership) &&
         !support::IsAnEdge(trigger.edge) && !trigger.part.run.has_value() &&
         trigger.part.path == PlaceOf(trigger).Path();
}

}  // namespace

DemandedWaits::DemandedWaits(
    Reaction& reaction, std::span<const Trigger> triggers,
    std::span<WaitMembership> watched,
    std::vector<AccessReport::PartOfVariable> outputs)
    : reaction_(&reaction),
      outputs_(std::move(outputs)),
      told_of_outputs_(outputs_.size()) {
  for (auto&& [trigger, membership] : std::views::zip(triggers, watched)) {
    if (WaitsForAnyChangeOfAll(trigger, membership)) {
      inputs_.push_back({.place = PlaceOf(trigger), .membership = &membership});
    }
  }
  for (auto&& [output, membership] :
       std::views::zip(outputs_, told_of_outputs_)) {
    // Enrolled once and taken off again, so that it holds from here on what
    // enrolling it later needs.
    membership.reads = support::ReadSet::None();
    EnrolOnPlace(
        membership, Observer(&reaction), WritesTold::kEach,
        Trigger::OfWhole(output.place));
    membership.Unlink();
  }
}

void DemandedWaits::EnrolOnTheWhole(
    const WatchedPlace& place, WaitMembership& membership) {
  place.ReportedTo()->Enrol(
      VariablePart{.path = place.Path(), .run = std::nullopt}, membership);
}

auto DemandedWaits::MayLeave(const OnPlace& input) const -> bool {
  return input.place.ReportedTo() != nullptr && input.place.Path().IsWhole() &&
         std::ranges::all_of(
             outputs_, [](const AccessReport::PartOfVariable& output) {
               return output.place.ReportedTo() != nullptr;
             });
}

void DemandedWaits::BeToldOfOutputs() {
  for (auto&& [output, membership] :
       std::views::zip(outputs_, told_of_outputs_)) {
    if (membership.told_of_the_part_written) {
      output.place.ReportedTo()->Enrol(
          AccessReport::LeafOf(*output.prefix, reaction_->Object()).part,
          membership);
    } else {
      EnrolOnTheWhole(output.place, membership);
    }
  }
}

void DemandedWaits::StopBeingToldOfOutputs() {
  for (WaitMembership& membership : told_of_outputs_) {
    membership.Unlink();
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
        EnrolOnTheWhole(input.place, membership);
      } else {
        away = true;
      }
    } else if (reached && !is_demanded && MayLeave(input)) {
      membership.Unlink();
      input.place.ReportedTo()->KeepWhenChanged();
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
  wasted_as_stretch_began_ = wasted;
  told_as_stretch_began_ = told;
}

void DemandedWaits::BeginBeingAway(std::uint8_t wasted, std::uint64_t told) {
  wasted_waiting_for_every_ =
      static_cast<std::uint8_t>(wasted - wasted_as_stretch_began_);
  told_waiting_for_every_ = told - told_as_stretch_began_;
  wasted_while_away_ = 0;
  wasted_as_stretch_began_ = wasted;
  told_as_stretch_began_ = told;
  // The run it leaves after told no change.
  told_as_last_run_began_ = told;
}

auto DemandedWaits::PaysAfterWastedRun(std::uint64_t told) -> bool {
  constexpr std::uint64_t kRunsAnAskedRunCosts = 1 + kRunsAskingCosts;
  // One such run gives no rate.
  constexpr std::uint64_t kFewestThatGiveARate = 2;
  ++wasted_while_away_;
  return wasted_while_away_ < kFewestThatGiveARate ||
         wasted_while_away_ * kRunsAnAskedRunCosts * told_waiting_for_every_ <=
             wasted_waiting_for_every_ * (told - told_as_stretch_began_);
}

void DemandedWaits::WaitForEveryInput() {
  StopBeingToldOfOutputs();
  for (const OnPlace& input : inputs_) {
    if (!input.membership->Linked()) {
      EnrolOnTheWhole(input.place, *input.membership);
    }
  }
}

auto DemandedWaits::VariableOf(const WaitMembership& told) const
    -> const Observable& {
  return *outputs_[static_cast<std::size_t>(&told - told_of_outputs_.data())]
              .place.ReportedTo();
}

void DemandedWaits::NarrowToPartsOf(const Observable& variable) {
  for (auto&& [output, membership] :
       std::views::zip(outputs_, told_of_outputs_)) {
    if (output.place.ReportedTo() == &variable) {
      membership.told_of_the_part_written = true;
    }
  }
}

auto DemandedWaits::LeftAndChangedSince(std::uint64_t turn_came) const
    -> WaitMembership* {
  const std::uint64_t since = std::max(turn_came, told_as_last_run_began_);
  const auto input = std::ranges::find_if(inputs_, [&](const OnPlace& each) {
    const WaitMembership& left = *each.membership;
    return !left.Linked() &&
           each.place.ReportedTo()->ChangedAt(left.told) > since;
  });
  return input != inputs_.end() ? input->membership : nullptr;
}

}  // namespace lyra::runtime

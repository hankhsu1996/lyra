#include "lyra/runtime/demanded_waits.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/read_set.hpp"

namespace lyra::runtime {

namespace {

// Whether `trigger`, enrolled as `membership`, waits for any change of all of
// what its place names and for nothing else.
auto WaitsForAnyChangeOfAll(
    const Trigger& trigger, const WaitMembership& membership) -> bool {
  return Observable::IsPlacedByBeingTold(membership) &&
         !support::IsAnEdge(trigger.edge) && !trigger.part.run.has_value() &&
         trigger.part.path == trigger.Place().Path();
}

}  // namespace

DemandedWaits::DemandedWaits(
    Reaction& reaction, std::span<const abi::JoinedProcess> joined,
    std::span<const Trigger> triggers, std::span<WaitMembership> watched,
    std::vector<AccessReport::PartOfVariable> outputs)
    : reaction_(&reaction),
      outputs_(std::move(outputs)),
      told_of_outputs_(outputs_.size()) {
  answers_.reserve(joined.size());
  for (const abi::JoinedProcess& process : joined) {
    answers_.push_back({.process = &process});
  }
  if (!joined.empty()) {
    read_at_.reserve(triggers.size());
    for (auto&& [trigger, membership] : std::views::zip(triggers, watched)) {
      read_at_.push_back({.reads = membership.reads, .place = trigger.Place()});
    }
  }
  for (auto&& [trigger, membership] : std::views::zip(triggers, watched)) {
    if (WaitsForAnyChangeOfAll(trigger, membership)) {
      inputs_.push_back({.place = trigger.Place(), .membership = &membership});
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

auto DemandedWaits::DemandedByJoined(std::uint64_t told) -> support::ReadSet {
  using support::ReadSet;
  // A place keeps when it changed from the first time this is asked on, which
  // is before there is an answer to stand.
  for (const ReadAt& read : read_at_) {
    if (Observable* const place = read.place.ReportedTo(); place != nullptr) {
      place->KeepWhenChanged();
    }
  }
  // An answer is worked out from the values as they stand, so each write that
  // changed one counts, whatever the reaction is told of.
  const auto stands = [&](const Answer& answer) {
    return answer.rests_on != ReadSet::Every() &&
           std::ranges::none_of(read_at_, [&](const ReadAt& read) {
             const Observable* const place = read.place.ReportedTo();
             return read.reads.Meets(answer.rests_on) &&
                    (place == nullptr ||
                     place->ChangedAt(WritesTold::kEach) > answer.told);
           });
  };
  ReadSet all = ReadSet::None();
  for (auto&& [which, answer] : std::views::enumerate(answers_)) {
    if (!stands(answer)) {
      const auto demanded = answer.process->alone->process->demanded;
      ReadSet own = ReadSet::Every();
      if (demanded != nullptr) {
        reaction_->CountAsked(static_cast<std::size_t>(which));
        own = ReadSet::FromNumber(demanded(reaction_->Object()));
      }
      answer.told = told;
      // One that can be asked answers every read where it has something left to
      // do, and then so do all of them as one.
      if (demanded != nullptr && own == ReadSet::Every()) {
        answer.rests_on = ReadSet::Every();
        return ReadSet::Every();
      }
      answer.rests_on = ReadSet::None();
      for (auto&& [index, of_the_one] :
           std::views::enumerate(answer.process->reads_of_the_one.Entries())) {
        if (!own.Meets(ReadSet::Of(static_cast<std::size_t>(index)))) {
          continue;
        }
        // What another of them writes stays as it is while what that one
        // rests on does, and that one is among those before this.
        const ReadSet input = ReadSet::FromNumber(of_the_one);
        answer.rests_on |= input == ReadSet::None() ? all : input;
      }
    }
    all |= answer.rests_on;
  }
  return all;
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

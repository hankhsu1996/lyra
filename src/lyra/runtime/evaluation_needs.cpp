// What the evaluations of one table need of one another, where a property is
// asked again at a later tick inside itself (LRM 16.12.17) or waits for what it
// comes to from the next tick on (LRM 16.12.12).

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/evaluation_table.hpp"
#include "lyra/support/evaluation_words.hpp"

namespace lyra::runtime {

using support::kLiveEvaluationsWord;

auto EvaluationTable::IsSet(std::uint64_t row, std::uint64_t word) const
    -> bool {
  return (blocks_[row / kRows]->words[word] & RowBit(row)) != 0;
}

void EvaluationTable::Set(std::uint64_t row, std::uint64_t word, bool value) {
  const std::uint64_t bit = RowBit(row);
  std::uint64_t& rows = blocks_[row / kRows]->words[word];
  rows = value ? rows | bit : rows & ~bit;
}

auto EvaluationTable::IsOpen(std::uint64_t row) const -> bool {
  const bool answered = (blocks_[row / kRows]->answered & RowBit(row)) != 0;
  return IsSet(row, kLiveEvaluationsWord) && !answered;
}

auto EvaluationTable::IsAskedFor(std::uint64_t row) const -> bool {
  return std::ranges::any_of(blocks_[row / kRows]->askers, [&](const auto& by) {
    return by.at(static_cast<std::size_t>(row % kRows)) != 0;
  });
}

auto EvaluationTable::Needs::GoesOnAs(const Needs& other) const -> bool {
  return held == other.held && ended_by == other.ended_by &&
         under == other.under &&
         std::ranges::is_permutation(needed, other.needed);
}

void EvaluationTable::MarkWentOn(std::uint64_t row) {
  const std::size_t at = FindBegun(row);
  if (at < begun_.size()) begun_[at].went_on = true;
}

void EvaluationTable::Need(
    std::uint64_t block, std::uint64_t rows, std::uint64_t evaluation,
    bool holds) {
  needs_.resize(Blocks() * kRows);
  if (rows == 0) return;
  Needs& of = needs_[evaluation];
  // One that whoever begins it needs is not asked for, and has none yet.
  if (of.needed_by.empty() && !IsAskedFor(evaluation)) {
    of.under = AroundWhatIsNeeded(EvaluationRowNumber(block, rows), holds);
    begun_.at(FindBegun(evaluation)).around = of.under;
  }
  for (std::uint64_t left = rows; left != 0; left &= left - 1) {
    const std::uint64_t row = EvaluationRowNumber(block, left);
    needs_[row].needed.push_back(
        NeededAnswer{.of = evaluation, .holds = holds});
    of.needed_by.push_back(row);
  }
}

auto EvaluationTable::AroundWhatIsNeeded(std::uint64_t row, bool holds) const
    -> std::vector<Under> {
  std::vector<Under> around = needs_[row].under;
  for (Under& under : around) under.holds = under.holds == holds;
  return around;
}

void EvaluationTable::StandUnder(
    std::uint64_t block, std::uint64_t rows, std::uint64_t abort, bool holds) {
  needs_.resize(Blocks() * kRows);
  for (std::uint64_t left = rows; left != 0; left &= left - 1) {
    std::vector<Under>& under = needs_[EvaluationRowNumber(block, left)].under;
    if (std::ranges::contains(under, abort, &Under::abort)) continue;
    under.push_back(Under{.abort = abort, .holds = holds});
  }
}

auto EvaluationTable::StandingUnder(
    std::uint64_t block, std::uint64_t abort) const -> std::uint64_t {
  std::uint64_t standing = 0;
  const std::uint64_t live = blocks_[block]->words[kLiveEvaluationsWord];
  for (std::uint64_t left = live; left != 0; left &= left - 1) {
    const std::uint64_t row = EvaluationRowNumber(block, left);
    if (row >= needs_.size()) break;
    if (!IsOpen(row)) continue;
    if (std::ranges::contains(needs_[row].under, abort, &Under::abort)) {
      standing |= RowBit(row);
    }
  }
  return standing;
}

void EvaluationTable::EndUnder(
    std::uint64_t block, std::uint64_t rows, std::uint64_t abort) {
  const std::uint64_t ending = rows & StandingUnder(block, abort);
  for (std::uint64_t left = ending; left != 0; left &= left - 1) {
    const std::uint64_t row = EvaluationRowNumber(block, left);
    Needs& needs = needs_[row];
    const auto by = std::ranges::find(needs.under, abort, &Under::abort);
    const auto depth =
        static_cast<std::size_t>(std::distance(needs.under.begin(), by));
    if (!needs.ended_by.has_value()) End(row);
    needs.ended_by = std::min(needs.ended_by.value_or(depth), depth);
  }
  LeaveUnwanted();
}

void EvaluationTable::End(std::uint64_t row) {
  const std::uint64_t block = row / kRows;
  const std::uint64_t bit = RowBit(row);
  RowBlock& of = *blocks_[block];
  for (std::uint64_t word = support::kFixedEvaluationWords;
       word < of.words.size(); ++word) {
    of.words[word] &= ~bit;
  }
  for (RowQueue& queue : of.queues) queue.Remove(bit);
  for (const auto& inner : inner_) inner->Forget(block, bit);
  DropNeeds(row);
}

auto EvaluationTable::BegunToNeed(
    std::uint64_t block, std::uint64_t row, std::uint64_t place, bool holds,
    std::uint64_t after) const -> std::uint64_t {
  const std::uint64_t by = EvaluationRowNumber(block, row);
  const std::vector<Under> around =
      by < needs_.size() ? AroundWhatIsNeeded(by, holds) : std::vector<Under>{};
  return NextBegunFrom(place, after, [&](const Begun& begun) {
    return !begun.went_on && begun.around == around;
  });
}

void EvaluationTable::NeedFrom(
    std::uint64_t block, std::uint64_t rows, std::uint64_t place, bool holds) {
  needs_.resize(Blocks() * kRows);
  // Those that stand under the same need the same one.
  for (std::uint64_t left = rows; left != 0;) {
    const std::vector<Under>& under =
        needs_[EvaluationRowNumber(block, left)].under;
    std::uint64_t alike = 0;
    for (std::uint64_t other = left; other != 0; other &= other - 1) {
      if (needs_[EvaluationRowNumber(block, other)].under != under) continue;
      alike |= other & (0 - other);
    }
    std::uint64_t begun =
        BegunToNeed(block, alike, place, holds, support::kNoEvaluation);
    if (begun == support::kNoEvaluation) begun = BeginRow(1, place);
    Need(block, alike, begun, holds);
    left &= ~alike;
  }
}

void EvaluationTable::DropNeeds(std::uint64_t row) {
  for (const NeededAnswer& need : std::exchange(needs_[row].needed, {})) {
    std::vector<std::uint64_t>& by = needs_[need.of].needed_by;
    by.erase(std::ranges::find(by, row));
    if (by.empty()) no_longer_needed_.push_back(need.of);
  }
}

void EvaluationTable::LeaveUnwanted() {
  while (!no_longer_needed_.empty()) {
    const std::uint64_t row = no_longer_needed_.back();
    no_longer_needed_.pop_back();
    if (!IsOpen(row) || !needs_[row].needed_by.empty() || IsAskedFor(row)) {
      continue;
    }
    RemoveRows(row / kRows, RowBit(row));
  }
}

void EvaluationTable::WorkOutOutcomes(
    Outcomes& outcomes, const Outcomes& own) const {
  bool more = true;
  while (more) {
    more = false;
    // Those begun later mostly stand after the ones that need them.
    for (std::uint64_t row = needs_.size(); row-- > 0;) {
      if (outcomes[row].has_value() || !IsOpen(row)) continue;
      const std::vector<NeededAnswer>& needed = needs_[row].needed;
      const bool fails =
          own[row] == std::optional(false) ||
          std::ranges::any_of(needed, [&](const NeededAnswer& need) {
            return outcomes[need.of] == std::optional(!need.holds);
          });
      const bool holds =
          own[row] == std::optional(true) &&
          std::ranges::all_of(needed, [&](const NeededAnswer& need) {
            return outcomes[need.of] == std::optional(need.holds);
          });
      if (!fails && !holds) continue;
      outcomes[row] = !fails;
      more = true;
    }
  }
}

void EvaluationTable::AnswerNeeded(
    std::uint64_t row, bool holds, const AnswerWords& words) {
  blocks_[row / kRows]->answered |= RowBit(row);
  Set(row, words.holds, holds);
  Set(row, words.fails, !holds);
  DropNeeds(row);
}

void EvaluationTable::TellAnswer(std::uint64_t row) {
  for (const std::uint64_t by : std::exchange(needs_[row].needed_by, {})) {
    std::erase_if(needs_[by].needed, [&](const NeededAnswer& need) {
      return need.of == row;
    });
  }
}

auto EvaluationTable::HandOn(std::uint64_t row, const AnswerWords& words)
    -> bool {
  Needs& needs = needs_[row];
  const auto needs_it_to_hold = [&](const NeededAnswer& need) {
    return need.of != row || need.holds;
  };
  const bool all_need_it_to_hold =
      std::ranges::all_of(needs.needed_by, [&](std::uint64_t by) {
        return std::ranges::all_of(needs_[by].needed, needs_it_to_hold);
      });
  if (!all_need_it_to_hold) return false;
  const auto to_hold = [](const NeededAnswer& need) { return need.holds; };
  std::vector<NeededAnswer> handed;
  std::ranges::copy_if(needs.needed, std::back_inserter(handed), to_hold);
  if (handed.empty()) return false;
  std::erase_if(needs.needed, to_hold);
  std::vector<std::uint64_t> needed_by = needs.needed_by;
  std::ranges::sort(needed_by);
  const auto repeated = std::ranges::unique(needed_by);
  needed_by.erase(repeated.begin(), repeated.end());
  for (const std::uint64_t by : needed_by) {
    std::vector<NeededAnswer>& onto = needs_[by].needed;
    for (const NeededAnswer& need : handed) {
      if (std::ranges::contains(onto, need)) continue;
      onto.push_back(need);
      needs_[need.of].needed_by.push_back(by);
    }
  }
  auto& askers = blocks_[row / kRows]->askers;
  for (const NeededAnswer& need : handed) {
    auto& onto = blocks_[need.of / kRows]->askers;
    if (onto.size() < askers.size()) onto.resize(askers.size());
    for (std::size_t by = 0; by < askers.size(); ++by) {
      onto[by].at(static_cast<std::size_t>(need.of % kRows)) |=
          askers[by].at(static_cast<std::size_t>(row % kRows));
    }
    std::vector<std::uint64_t>& of = needs_[need.of].needed_by;
    of.erase(std::ranges::find(of, row));
  }
  MarkWentOn(row);
  if (needs.held && needs.needed.empty()) {
    AnswerNeeded(row, true, words);
    TellAnswer(row);
  }
  return true;
}

void EvaluationTable::DropSubsumed(std::uint64_t row) {
  std::vector<NeededAnswer>& needed = needs_[row].needed;
  const auto is_unmet = [&](const NeededAnswer& need) {
    return std::ranges::contains(
        needed, NeededAnswer{.of = need.of, .holds = !need.holds});
  };
  const auto follows = [&](const NeededAnswer& need) {
    return !need.holds && std::ranges::any_of(needs_[need.of].needed, is_unmet);
  };
  // One at a time, since two can each follow from the other.
  for (auto need = std::ranges::find_if(needed, follows); need != needed.end();
       need = std::ranges::find_if(needed, follows)) {
    std::vector<std::uint64_t>& by = needs_[need->of].needed_by;
    by.erase(std::ranges::find(by, row));
    if (by.empty()) no_longer_needed_.push_back(need->of);
    needed.erase(need);
  }
}

auto EvaluationTable::NeedInstead(
    std::uint64_t row, std::span<const NeededAnswer> same) -> bool {
  std::vector<std::uint64_t> still;
  bool any = false;
  for (const std::uint64_t by : std::exchange(needs_[row].needed_by, {})) {
    std::vector<NeededAnswer>& needed = needs_[by].needed;
    auto need =
        std::ranges::find(needed, NeededAnswer{.of = row, .holds = true});
    // That not all of several hold is no answer of one of them.
    if (need == needed.end() && same.size() == 1) {
      need = std::ranges::find(needed, row, &NeededAnswer::of);
    }
    if (need == needed.end()) {
      still.push_back(by);
      continue;
    }
    any = true;
    const bool holds = need->holds;
    needed.erase(need);
    for (const NeededAnswer& one : same) {
      const NeededAnswer instead{.of = one.of, .holds = one.holds == holds};
      if (std::ranges::contains(needed, instead)) continue;
      needed.push_back(instead);
      needs_[one.of].needed_by.push_back(by);
    }
  }
  needs_[row].needed_by = std::move(still);
  return any;
}

auto EvaluationTable::PassOver(std::uint64_t row) -> bool {
  const Needs& needs = needs_[row];
  if (!needs.held || needs.needed.empty()) return false;
  if (!NeedInstead(row, needs.needed)) return false;
  if (needs.needed_by.empty()) {
    MarkWentOn(row);
    no_longer_needed_.push_back(row);
  }
  return true;
}

void EvaluationTable::Resolve(
    std::uint64_t holds, std::uint64_t fails, std::uint64_t waits) {
  // What was worked out stands until they say anew what they come to, or
  // another that begins at this tick takes it.
  if (resolved_telling_ == tellings_ && resolved_ == taken_) return;
  resolved_telling_ = tellings_;
  resolved_ = taken_;
  const AnswerWords words{.holds = holds, .fails = fails};
  needs_.resize(Blocks() * kRows);
  Outcomes outcomes(needs_.size());
  Outcomes own(needs_.size());
  for (std::uint64_t row = 0; row < needs_.size(); ++row) {
    if (!IsSet(row, kLiveEvaluationsWord)) continue;
    Needs& needs = needs_[row];
    if (!IsOpen(row)) {
      outcomes[row] = IsSet(row, holds);
      continue;
    }
    needs.held = needs.held || IsSet(row, holds);
    if (needs.held) own[row] = true;
    if (IsSet(row, fails)) own[row] = false;
    if (needs.ended_by.has_value()) {
      own[row] = needs.under[*needs.ended_by].holds;
    }
    Set(row, holds, false);
  }
  WorkOutOutcomes(outcomes, own);
  for (std::uint64_t row = 0; row < needs_.size(); ++row) {
    if (IsOpen(row) && outcomes[row].has_value()) {
      AnswerNeeded(row, *outcomes[row], words);
    }
  }
  for (std::uint64_t row = 0; row < needs_.size(); ++row) {
    if (outcomes[row].has_value()) TellAnswer(row);
  }
  LeaveUnwanted();
  bool more = true;
  while (more) {
    more = false;
    for (std::uint64_t row = 0; row < needs_.size(); ++row) {
      if (IsOpen(row)) DropSubsumed(row);
    }
    LeaveUnwanted();
    for (std::uint64_t row = 0; row < needs_.size(); ++row) {
      if (!IsOpen(row) || needs_[row].needed.empty()) continue;
      const bool went = HandOn(row, words) || PassOver(row);
      more = more || went;
    }
    LeaveUnwanted();
  }
  for (const auto& block : blocks_) {
    block->words[waits] = block->words[kLiveEvaluationsWord] & ~block->answered;
  }
}

void EvaluationTable::ResolveAsItStands(
    std::uint64_t holds, std::uint64_t would_hold, std::uint64_t would_fail) {
  needs_.resize(Blocks() * kRows);
  Outcomes outcomes(needs_.size());
  Outcomes own(needs_.size());
  for (std::uint64_t row = 0; row < needs_.size(); ++row) {
    if (IsOpen(row)) {
      own[row] = !IsSet(row, would_fail);
    } else if (IsSet(row, kLiveEvaluationsWord)) {
      outcomes[row] = IsSet(row, holds);
    }
  }
  WorkOutOutcomes(outcomes, own);
  for (std::uint64_t row = 0; row < needs_.size(); ++row) {
    if (!IsSet(row, kLiveEvaluationsWord)) continue;
    const bool comes_to_hold = outcomes[row].value_or(false);
    Set(row, would_hold, comes_to_hold);
    Set(row, would_fail, !comes_to_hold);
  }
}

}  // namespace lyra::runtime

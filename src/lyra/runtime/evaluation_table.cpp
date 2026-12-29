#include "lyra/runtime/evaluation_table.hpp"

#include <algorithm>
#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iterator>
#include <memory>
#include <ranges>
#include <utility>
#include <vector>

#include "lyra/runtime/tick_sets.hpp"
#include "lyra/support/evaluation_words.hpp"
#include "lyra/support/tick_set.hpp"

namespace lyra::runtime {

namespace {

using support::kBegunEvaluationsWord;
using support::kLeavingEvaluationsWord;
using support::kLiveEvaluationsWord;
using support::kSharedEvaluationsWord;

// How many rows are to be vacant once room was made, so that it is made once in
// as many ticks at most.
constexpr std::uint32_t kRoom = 16;

// The rows of `among` that `word` says the same of as of the row `as`.
auto AlikeIn(std::uint64_t word, std::uint32_t as, std::uint64_t among)
    -> std::uint64_t {
  return among & ((word & RowBit(as)) != 0 ? word : ~word);
}

}  // namespace

void RowQueue::Count(std::size_t from, std::size_t to) {
  std::uint64_t onward = 0;
  for (std::size_t at = to; at-- > from;) {
    onward |= waits_[at].rows;
    waits_[at].onward = onward;
  }
}

void RowQueue::Push(std::uint64_t rows, std::uint64_t seen) {
  if (rows == 0) return;
  const std::uint64_t since = now_ - seen;
  if (released_end_ != waits_.size() && waits_.back().since == since) {
    // No longer what it was as it was counted, it is one of those after.
    waits_.back().rows |= rows;
    unreleased_counted_ = std::min(unreleased_counted_, waits_.size() - 1);
    unreleased_after_ |= waits_.back().rows;
    return;
  }
  unreleased_after_ |= rows;
  if (waits_.size() == waits_.capacity() && head_ != 0 &&
      head_ * 2 >= waits_.size()) {
    waits_.erase(
        waits_.begin(),
        std::next(waits_.begin(), static_cast<std::ptrdiff_t>(head_)));
    released_end_ -= head_;
    released_counted_ -= std::min(released_counted_, head_);
    unreleased_counted_ -= std::min(unreleased_counted_, head_);
    head_ = 0;
  }
  waits_.push_back(Wait{.since = since, .rows = rows, .onward = 0});
}

void RowQueue::ReleaseOldest() {
  if (released_end_ >= unreleased_counted_) {
    Count(released_end_, waits_.size());
    unreleased_counted_ = waits_.size();
    unreleased_after_ = 0;
  }
  released_after_ |= waits_[released_end_].rows;
  ++released_end_;
}

void RowQueue::DropOldest() {
  if (head_ >= released_counted_) {
    Count(head_, released_end_);
    released_counted_ = released_end_;
    released_after_ = 0;
  }
  ++head_;
}

auto RowQueue::Release(std::uint64_t least, std::uint64_t most)
    -> std::uint64_t {
  ++now_;
  while (released_end_ != waits_.size() &&
         now_ - waits_[released_end_].since >= least) {
    ReleaseOldest();
  }
  const std::uint64_t released = Released();
  while (head_ != released_end_ && now_ - waits_[head_].since >= most) {
    DropOldest();
  }
  if (head_ == waits_.size()) Clear();
  return released;
}

void RowQueue::Remove(std::uint64_t rows) {
  if ((Waiting() & rows) == 0) return;
  std::size_t kept = 0;
  std::size_t released = 0;
  for (std::size_t at = head_; at < waits_.size(); ++at) {
    const Wait wait = waits_[at];
    const std::uint64_t left = wait.rows & ~rows;
    if (left == 0) continue;
    if (at < released_end_) ++released;
    waits_[kept++] = Wait{.since = wait.since, .rows = left, .onward = 0};
  }
  waits_.resize(kept);
  head_ = 0;
  released_end_ = released;
  Count(0, released_end_);
  released_counted_ = released_end_;
  released_after_ = 0;
  Count(released_end_, waits_.size());
  unreleased_counted_ = waits_.size();
  unreleased_after_ = 0;
}

void RowQueue::Clear() {
  waits_.clear();
  head_ = 0;
  released_end_ = 0;
  released_counted_ = 0;
  unreleased_counted_ = 0;
  released_after_ = 0;
  unreleased_after_ = 0;
}

auto RowQueue::WaitingAs(std::uint32_t as, std::uint64_t among) const
    -> std::uint64_t {
  for (std::size_t at = head_; at < waits_.size(); ++at) {
    among = AlikeIn(waits_[at].rows, as, among);
  }
  return among;
}

void RowQueue::AddRemaining(
    support::TickSet& ticks, std::uint64_t row, std::uint64_t least,
    std::uint64_t most) const {
  for (std::size_t at = head_; at < waits_.size(); ++at) {
    if ((waits_[at].rows & row) == 0) continue;
    const std::uint64_t seen = now_ - waits_[at].since;
    ticks.AddBetween(
        least > seen ? least - seen : 1,
        most == support::kNoLastTick ? most : most - seen);
  }
}

auto EvaluationTable::RowBlock::EvaluationsOf(std::uint32_t row) const
    -> std::uint64_t {
  return (words[kSharedEvaluationsWord] & RowBit(row)) != 0 ? evaluations[row]
                                                            : 1;
}

void EvaluationTable::RowBlock::SetEvaluations(
    std::uint32_t row, std::uint64_t count) {
  if (count == 1) return;
  evaluations.resize(kRows);
  evaluations[row] = count;
  words[kSharedEvaluationsWord] |= RowBit(row);
}

void EvaluationTable::Install(
    std::uint64_t words, std::uint64_t queues, std::uint64_t inner) {
  words_ = words;
  queues_ = queues;
  blocks_.clear();
  AddBlock();
  inner_.clear();
  for (std::uint64_t table = 0; table < inner; ++table) {
    inner_.push_back(std::make_unique<EvaluationTable>());
    inner_.back()->around_ = this;
  }
}

auto EvaluationTable::HasVacant(std::size_t rows) const -> bool {
  for (const auto& block : blocks_) {
    for (std::uint64_t left = block->Vacant(); left != 0; left &= left - 1) {
      if (rows <= 1) return true;
      --rows;
    }
  }
  return rows == 0;
}

void EvaluationTable::RemoveLeaving(RowBlock& block) {
  const std::uint64_t leaving =
      std::exchange(block.words[kLeavingEvaluationsWord], 0);
  if (leaving == 0) return;
  for (RowQueue& queue : block.queues) queue.Remove(leaving);
}

auto EvaluationTable::AskingAs(
    std::uint64_t asker, std::uint32_t as, std::uint64_t among) const
    -> std::uint64_t {
  for (const auto& block : blocks_) {
    if (asker >= block->askers.size()) continue;
    for (const std::uint64_t rows : block->askers[asker]) {
      among = AlikeIn(rows, as, among);
    }
  }
  return among;
}

auto EvaluationTable::LacksRoom() -> bool {
  const std::size_t wanted = std::max(begun_.size(), std::size_t{1});
  if (HasVacant(wanted)) return false;
  for (const auto& block : blocks_) RemoveLeaving(*block);
  return !HasVacant(std::max<std::size_t>(wanted, kRoom));
}

auto EvaluationTable::StandingAs(std::uint64_t block, std::uint64_t row) const
    -> std::uint64_t {
  const RowBlock& of = *blocks_[block];
  const std::uint64_t live = of.words[kLiveEvaluationsWord];
  if ((live & row) == 0) return 0;
  const auto as = static_cast<std::uint32_t>(std::countr_zero(row));
  const std::uint64_t past = live & ~(row | (row - 1));
  std::uint64_t alike = AlikeIn(of.answered, as, past);
  if (!needs_.empty()) {
    const Needs& needs = needs_[EvaluationRowNumber(block, row)];
    for (std::uint64_t left = alike; left != 0; left &= left - 1) {
      if (needs_[EvaluationRowNumber(block, left)].GoesOnAs(needs)) continue;
      alike &= ~(left & (0 - left));
    }
  }
  for (const std::uint64_t word :
       of.words | std::views::drop(kBegunEvaluationsWord)) {
    alike = AlikeIn(word, as, alike);
  }
  for (const RowQueue& queue : of.queues) alike = queue.WaitingAs(as, alike);
  for (const auto& inner : inner_) alike = inner->AskingAs(block, as, alike);
  return alike;
}

void EvaluationTable::Share(
    std::uint64_t block, std::uint64_t into, std::uint64_t other) {
  RowBlock& of = *blocks_[block];
  const auto kept = static_cast<std::uint32_t>(std::countr_zero(into));
  const auto left = static_cast<std::uint32_t>(std::countr_zero(other));
  of.SetEvaluations(kept, of.EvaluationsOf(kept) + of.EvaluationsOf(left));
  if (!of.beginnings.empty()) {
    of.beginnings[kept].tick =
        std::max(of.beginnings[kept].tick, of.beginnings[left].tick);
  }
  for (auto& askers : of.askers) {
    askers.at(kept) |= std::exchange(askers.at(left), 0);
  }
  for (std::uint64_t& word : of.words) word &= ~other;
  of.answered &= ~other;
  if (!needs_.empty()) {
    const std::uint64_t number = EvaluationRowNumber(block, other);
    const std::array same{
        NeededAnswer{.of = EvaluationRowNumber(block, into), .holds = true}};
    NeedInstead(number, same);
    DropNeeds(number);
    needs_[number] = Needs{};
  }
  for (const auto& inner : inner_) inner->Forget(block, other);
  of.words[kLeavingEvaluationsWord] |= other;
}

void EvaluationTable::ShareRows(std::uint64_t number) {
  RowBlock& block = *blocks_[number];
  for (std::uint64_t left = block.words[kLiveEvaluationsWord]; left != 0;) {
    const std::uint64_t row = left & (0 - left);
    const std::uint64_t alike = StandingAs(number, row);
    left &= ~(row | alike);
    for (std::uint64_t others = alike; others != 0; others &= others - 1) {
      Share(number, row, others & (0 - others));
    }
  }
  RemoveLeaving(block);
}

void EvaluationTable::MakeRoom() {
  const std::size_t wanted = std::max<std::size_t>(begun_.size(), kRoom);
  for (const auto& block : blocks_) RemoveLeaving(*block);
  if (HasVacant(wanted)) return;
  if (!keeps_values_) {
    for (std::uint64_t block = 0; block < Blocks(); ++block) ShareRows(block);
  }
  while (!HasVacant(wanted)) AddBlock();
}

void EvaluationTable::AddBlock() {
  blocks_.push_back(std::make_unique<RowBlock>());
  blocks_.back()->words.resize(words_);
  blocks_.back()->queues.resize(queues_);
  if (!needs_.empty()) needs_.resize(Blocks() * kRows);
}

void EvaluationTable::ForgetBegun() {
  for (const Begun& begun : begun_) {
    std::vector<std::uint64_t>& words = blocks_[begun.row / kRows]->words;
    words[kBegunEvaluationsWord] = 0;
    words[begun.place] = 0;
  }
}

// Rows are shared here and nowhere later in the tick, since from here on the
// code of the property holds some of them by their numbers.
auto EvaluationTable::BeginTick(std::uint64_t evaluations) -> std::uint64_t {
  ++now_;
  for (const auto& inner : inner_) {
    inner->LeaveAnswered();
    inner->BeginTick(0);
  }
  ForgetBegun();
  if (!keeps_values_ && LacksRoom()) MakeRoom();
  begun_.clear();
  runs_for_.clear();
  if (evaluations != 0) BeginRow(evaluations, kBegunEvaluationsWord);
  taken_ = begun_.size();
  return Blocks();
}

auto EvaluationTable::TakeRow(std::uint64_t evaluations, std::uint64_t word)
    -> std::uint64_t {
  const auto vacant = [](const auto& block) { return block->Vacant() != 0; };
  auto into = std::ranges::find_if(blocks_, vacant);
  if (into == blocks_.end()) {
    AddBlock();
    into = std::prev(blocks_.end());
  }
  RowBlock& block = **into;
  const auto row = static_cast<std::uint32_t>(std::countr_zero(block.Vacant()));
  block.words[kLiveEvaluationsWord] |= RowBit(row);
  block.words[word] |= RowBit(row);
  block.SetEvaluations(row, evaluations);
  return EvaluationRowNumber(
      static_cast<std::uint64_t>(std::distance(blocks_.begin(), into)),
      RowBit(row));
}

auto EvaluationTable::BeginRow(std::uint64_t evaluations, std::uint64_t place)
    -> std::uint64_t {
  const std::uint64_t number = TakeRow(evaluations, place);
  blocks_[number / kRows]->words[kBegunEvaluationsWord] |= RowBit(number);
  AddBegun(number, place);
  return number;
}

void EvaluationTable::AddBegun(std::uint64_t row, std::uint64_t place) {
  std::vector<Beginning>& beginnings = blocks_[row / kRows]->beginnings;
  beginnings.resize(kRows);
  beginnings[row % kRows] = Beginning{.tick = now_, .order = begun_.size()};
  begun_.push_back(
      Begun{.row = row, .place = place, .around = {}, .went_on = false});
}

auto EvaluationTable::FindBegun(std::uint64_t row) const -> std::size_t {
  const std::size_t at = blocks_[row / kRows]->beginnings[row % kRows].order;
  return at < begun_.size() && begun_[at].row == row ? at : begun_.size();
}

auto EvaluationTable::Stand(std::uint64_t word) -> std::uint64_t {
  if (!keeps_values_ && LacksRoom()) MakeRoom();
  return TakeRow(1, word);
}

void EvaluationTable::BeginStanding(std::uint64_t word) {
  for (std::uint64_t number = 0; number < Blocks(); ++number) {
    RowBlock& block = *blocks_[number];
    const std::uint64_t rows = std::exchange(block.words[word], 0);
    block.words[kBegunEvaluationsWord] |= rows;
    for (std::uint64_t left = rows; left != 0; left &= left - 1) {
      AddBegun(EvaluationRowNumber(number, left), kBegunEvaluationsWord);
    }
  }
  taken_ = begun_.size();
}

auto EvaluationTable::Covers(
    const EvaluationTable* from, std::uint64_t asker, std::uint64_t rows,
    std::uint64_t evaluation) const -> bool {
  const auto& askers = blocks_[evaluation / kRows]->askers;
  const auto row = static_cast<std::size_t>(evaluation % kRows);
  const auto asked_by = [&](std::uint64_t by) {
    return by < askers.size() ? askers[by].at(row) : 0;
  };
  if (from != this) return (rows & ~asked_by(asker)) == 0;
  // What one needs is not asked for on behalf of those asking for it.
  if (!needs_.empty()) return false;
  const auto& going_on = blocks_[asker]->askers;
  for (std::uint64_t left = rows; left != 0; left &= left - 1) {
    const auto one = static_cast<std::size_t>(std::countr_zero(left));
    for (std::uint64_t by = 0; by < going_on.size(); ++by) {
      if ((going_on[by].at(one) & ~asked_by(by)) != 0) return false;
    }
  }
  return true;
}

auto EvaluationTable::BegunFor(
    const EvaluationTable* from, std::uint64_t asker, std::uint64_t rows,
    std::uint64_t place, std::uint64_t after) const -> std::uint64_t {
  return NextBegunFrom(place, after, [&](const Begun& begun) {
    return begun.around.empty() &&
           (!begun.went_on || Covers(from, asker, rows, begun.row));
  });
}

auto EvaluationTable::NextBegunFrom(
    std::uint64_t place, std::uint64_t after,
    const std::function<bool(const Begun&)>& serves) const -> std::uint64_t {
  const std::size_t passed =
      after == support::kNoEvaluation ? 0 : FindBegun(after) + 1;
  for (const Begun& begun : begun_ | std::views::drop(passed)) {
    if (begun.place == place && IsSet(begun.row, kLiveEvaluationsWord) &&
        serves(begun)) {
      return begun.row;
    }
  }
  return support::kNoEvaluation;
}

void EvaluationTable::Join(
    const EvaluationTable* from, std::uint64_t asker, std::uint64_t rows,
    std::uint64_t evaluation) {
  auto& askers = blocks_[evaluation / kRows]->askers;
  const auto row = static_cast<std::size_t>(evaluation % kRows);
  if (from != this) {
    if (asker >= askers.size()) askers.resize(asker + 1);
    askers[asker].at(row) |= rows;
    return;
  }
  const auto& going_on = blocks_[asker]->askers;
  if (askers.size() < going_on.size()) askers.resize(going_on.size());
  for (std::uint64_t left = rows; left != 0; left &= left - 1) {
    const auto one = static_cast<std::size_t>(std::countr_zero(left));
    for (std::size_t by = 0; by < going_on.size(); ++by) {
      askers[by].at(row) |= going_on[by].at(one);
    }
    MarkWentOn(EvaluationRowNumber(asker, left));
  }
}

auto EvaluationTable::Begin(
    const EvaluationTable* from, std::uint64_t asker, std::uint64_t rows,
    std::uint64_t place) -> std::uint64_t {
  const std::uint64_t begun = BeginRow(1, place);
  Join(from, asker, rows, begun);
  return begun;
}

void EvaluationTable::Ask(
    const EvaluationTable* from, std::uint64_t asker, std::uint64_t rows,
    std::uint64_t place) {
  if (rows == 0) return;
  const std::uint64_t begun =
      BegunFor(from, asker, rows, place, support::kNoEvaluation);
  if (begun == support::kNoEvaluation) {
    Begin(from, asker, rows, place);
  } else {
    Join(from, asker, rows, begun);
  }
}

auto EvaluationTable::NextBegun() -> std::uint64_t {
  if (taken_ == begun_.size()) return support::kNoEvaluation;
  return begun_[taken_++].row;
}

auto EvaluationTable::RunsFor::Add(const Part& part) -> bool {
  const bool is_new = known.emplace(part.table, part.row, part.begun).second;
  if (is_new) parts.push_back(part);
  return is_new;
}

auto EvaluationTable::BegunAt(std::uint64_t row) const -> std::uint64_t {
  return blocks_[row / kRows]->beginnings[row % kRows].tick;
}

void EvaluationTable::RunFor(
    const EvaluationTable* from, std::uint64_t asker, std::uint64_t rows,
    std::uint64_t evaluation) {
  if (evaluation >= runs_for_.size()) runs_for_.resize(evaluation + 1);
  for (std::uint64_t left = rows; left != 0; left &= left - 1) {
    const std::uint64_t row = EvaluationRowNumber(asker, left);
    runs_for_[evaluation].Add(
        Part{.table = from, .row = row, .begun = from->BegunAt(row)});
  }
}

// Each part known is asked again whom it is of, since more can have joined it.
// One that has left since is of nobody, whether or not another is in its row.
auto EvaluationTable::AttemptsYetToRun(std::uint64_t block, std::uint64_t row)
    -> std::uint64_t {
  const std::uint64_t evaluation = EvaluationRowNumber(block, row);
  if (evaluation >= runs_for_.size()) return 0;
  RunsFor& runs_for = runs_for_[evaluation];
  std::vector<Part> to_ask = runs_for.parts;
  const auto add = [&](const EvaluationTable* table, std::uint64_t number) {
    const Part part{
        .table = table, .row = number, .begun = table->BegunAt(number)};
    if (runs_for.Add(part)) to_ask.push_back(part);
  };
  while (!to_ask.empty()) {
    const Part part = to_ask.back();
    to_ask.pop_back();
    if (part.table->BegunAt(part.row) != part.begun) continue;
    const auto& askers = part.table->blocks_[part.row / kRows]->askers;
    std::uint64_t asker = 0;
    for (const auto& asked_by : askers) {
      std::uint64_t asking =
          asked_by.at(static_cast<std::size_t>(part.row % kRows));
      for (; asking != 0; asking &= asking - 1) {
        add(part.table->around_, EvaluationRowNumber(asker, asking));
      }
      ++asker;
    }
    if (part.row >= part.table->needs_.size()) continue;
    for (const std::uint64_t by : part.table->needs_[part.row].needed_by) {
      add(part.table, by);
    }
  }
  std::uint64_t attempts = 0;
  for (const Part& part :
       runs_for.parts | std::views::drop(runs_for.answered)) {
    if (part.table->around_ != nullptr) continue;
    attempts += part.table->Evaluations(part.row / kRows, RowBit(part.row));
  }
  runs_for.answered = runs_for.parts.size();
  return attempts;
}

auto EvaluationTable::Askers(std::uint64_t asker, std::uint64_t word) const
    -> std::uint64_t {
  std::uint64_t asking = 0;
  for (const auto& block : blocks_) {
    if (asker >= block->askers.size()) continue;
    const auto& askers = block->askers[asker];
    for (std::uint64_t left = block->words[word]; left != 0; left &= left - 1) {
      asking |= askers.at(static_cast<std::size_t>(std::countr_zero(left)));
    }
  }
  return asking;
}

void EvaluationTable::LeaveAnswered() {
  ++tellings_;
  for (std::uint64_t number = 0; number < Blocks(); ++number) {
    const std::uint64_t answered = blocks_[number]->answered;
    if (answered != 0) Settle(number, answered);
  }
}

void EvaluationTable::Forget(std::uint64_t asker, std::uint64_t rows) {
  if (rows == 0) return;
  for (std::uint64_t number = 0; number < Blocks(); ++number) {
    RowBlock& block = *blocks_[number];
    if (asker >= block.askers.size()) continue;
    std::uint64_t left_alone = 0;
    for (std::uint32_t row = 0; row < kRows; ++row) {
      std::uint64_t& asking = block.askers[asker].at(row);
      if ((asking & rows) == 0) continue;
      asking &= ~rows;
      const std::uint64_t evaluation = EvaluationRowNumber(number, RowBit(row));
      const bool needed =
          evaluation < needs_.size() && !needs_[evaluation].needed_by.empty();
      if (!IsAskedFor(evaluation) && !needed) left_alone |= RowBit(row);
    }
    if (left_alone != 0) Settle(number, left_alone);
  }
}

void EvaluationTable::Wait(
    std::uint64_t block, std::uint64_t queue, std::uint64_t rows,
    std::uint64_t seen) {
  RowQueue& waiting = blocks_[block]->queues[queue];
  // A queue nothing alive waits in is not told what comes, so what is left
  // there may have begun to wait later than `rows` did, by the count it keeps.
  if (Waiting(block, queue) == 0) waiting.Clear();
  waiting.Push(rows, seen);
}

auto EvaluationTable::Release(
    std::uint64_t block, std::uint64_t queue, std::uint64_t least,
    std::uint64_t most) -> std::uint64_t {
  RowBlock& of = *blocks_[block];
  return of.queues[queue].Release(least, most) & of.words[kLiveEvaluationsWord];
}

auto EvaluationTable::Waiting(std::uint64_t block, std::uint64_t queue) const
    -> std::uint64_t {
  const RowBlock& of = *blocks_[block];
  return of.queues[queue].Waiting() & of.words[kLiveEvaluationsWord];
}

void EvaluationTable::Withdraw(
    std::uint64_t block, std::uint64_t rows, std::uint64_t first_word,
    std::uint64_t end_word, std::uint64_t first_queue, std::uint64_t end_queue,
    std::uint64_t first_inner, std::uint64_t end_inner) {
  RowBlock& of = *blocks_[block];
  for (std::uint64_t word = first_word; word < end_word; ++word) {
    of.words[word] &= ~rows;
  }
  for (std::uint64_t queue = first_queue; queue < end_queue; ++queue) {
    of.queues[queue].Remove(rows);
  }
  for (std::uint64_t inner = first_inner; inner < end_inner; ++inner) {
    inner_[inner]->Forget(block, rows);
  }
}

auto EvaluationTable::Asked(
    std::uint64_t asker, std::uint64_t rows, std::uint64_t block) const
    -> std::uint64_t {
  const RowBlock& of = *blocks_[block];
  if (asker >= of.askers.size()) return 0;
  std::uint64_t asked = 0;
  for (std::uint32_t row = 0; row < kRows; ++row) {
    if ((of.askers[asker].at(row) & rows) != 0) asked |= RowBit(row);
  }
  return asked;
}

auto EvaluationTable::Remaining(
    TickSets* sets, std::uint64_t block, std::uint64_t queue, std::uint64_t row,
    std::uint64_t least, std::uint64_t most) const -> std::uint64_t {
  return sets->Keep([&](support::TickSet& ticks) {
    blocks_[block]->queues[queue].AddRemaining(ticks, row, least, most);
  });
}

auto EvaluationTable::Evaluations(std::uint64_t block, std::uint64_t rows) const
    -> std::uint64_t {
  const RowBlock& of = *blocks_[block];
  const std::uint64_t shared = rows & of.words[kSharedEvaluationsWord];
  auto evaluations = static_cast<std::uint64_t>(std::popcount(rows & ~shared));
  for (std::uint64_t left = shared; left != 0; left &= left - 1) {
    evaluations +=
        of.EvaluationsOf(static_cast<std::uint32_t>(std::countr_zero(left)));
  }
  return evaluations;
}

void EvaluationTable::Settle(std::uint64_t block, std::uint64_t rows) {
  RemoveRows(block, rows);
  LeaveUnwanted();
}

void EvaluationTable::RemoveRows(std::uint64_t block, std::uint64_t rows) {
  RowBlock& of = *blocks_[block];
  if (!needs_.empty()) {
    for (std::uint64_t left = rows; left != 0; left &= left - 1) {
      const std::uint64_t row = EvaluationRowNumber(block, left);
      DropNeeds(row);
      needs_[row] = Needs{};
    }
  }
  // A row is one evaluation's all through a tick, whose number tells it apart
  // among those that began at it, and one with waits still queued is no other's
  // until they are removed.
  std::uint64_t taken = of.words[kBegunEvaluationsWord];
  for (const RowQueue& queue : of.queues) taken |= queue.Waiting();
  for (std::uint64_t& word : of.words) word &= ~rows;
  of.words[kLeavingEvaluationsWord] |= taken & rows;
  of.answered &= ~rows;
  for (auto& askers : of.askers) {
    for (std::uint64_t left = rows; left != 0; left &= left - 1) {
      askers.at(static_cast<std::size_t>(std::countr_zero(left))) = 0;
    }
  }
  for (const auto& inner : inner_) inner->Forget(block, rows);
}

}  // namespace lyra::runtime

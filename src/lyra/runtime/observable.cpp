#include "lyra/runtime/observable.hpp"

#include <algorithm>
#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <limits>
#include <map>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/clocked_processes.hpp"
#include "lyra/runtime/fanout.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/part_waits.hpp"
#include "lyra/runtime/position_readers.hpp"
#include "lyra/runtime/preponed_snapshot.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/run_queue.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/scope_exit.hpp"
#include "lyra/runtime/time_slot.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/runtime/waits_reached.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/kept_copy.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

namespace {

// Has `tell` tell the waits on one part `change` may have changed, whose least
// significant bit is at `lowest`: each for any change of the part, and each for
// an edge that bit made (LRM 9.4.2).
template <class Tell>
void TellPart(
    EdgeLists& waits, std::int64_t lowest, const Change& change,
    const Tell& tell) {
  for (const support::EventEdge edge : kEveryEdge) {
    IntrusiveHList<WaitMembership>& enrolled = waits.For(edge);
    if (!enrolled.Empty() &&
        (!support::IsAnEdge(edge) || change.IsAnEventAt(lowest, edge))) {
      tell(enrolled);
    }
  }
}

// Whether `change`, of the part of a place at `at`, reached anything of the
// place, as a wait reading all of it asks.
auto ReachesThePlace(const PartPath& at, const Change& change) -> bool {
  return !at.Steps().empty() || !change.ReachesNothing();
}

}  // namespace

// The nodes one step below a part, by the step that reaches each. A node stays
// where it is made, since the waits enrolled at it point into it.
struct Observable::Children {
  std::map<std::uint32_t, Node> by_step;
};

namespace {

// Visits each piece holding a position `change` moved, where the positions from
// `from` to `end` are cut into pieces: `visit` is handed the first such
// position of the piece and the one it was handed before, or the lowest there
// is, and answers where the piece ends.
template <class Visit>
void ForEachMovedPiece(
    const Change& change, std::int64_t from, std::int64_t end, Visit visit) {
  std::int64_t last_moved = std::numeric_limits<std::int64_t>::min();
  while (from < end) {
    const std::int64_t first = FirstMarkedWith(from);
    const PositionMarks moved = change.EventsIn(
        first, MarksOf({.first = from, .count = end - from}, first),
        support::EventEdge::kAnyChange);
    if (moved == 0U) {
      from = EndOf({.first = first, .count = kPositionsMarked});
      continue;
    }
    const std::int64_t at = first + std::countr_zero(moved);
    from = visit(at, last_moved);
    last_moved = at;
  }
}

}  // namespace

// The waits on runs of one part's positions, each run a part of its own, made
// when a wait first reads it and kept where it is made, since the waits
// enrolled on it point into it.
//
// A run of one position -- one bit, one element -- is what nearly every such
// wait reads, so those are kept apart from longer runs, by the position, in
// pages of consecutive positions made when a wait first reads one of them. A
// page keeps the list heads of each kind of wait only once a wait of that kind
// reads one of its positions, since the waits on one position are nearly
// always of one kind, and marks which of its positions a wait has read. A
// position's waits so cost one list head of the kind they are, and a page its
// share of the positions it holds. Each page holding a position a change
// reached asks the change once which of the positions read it moved, so what a
// change costs follows those and the pages it reached.
//
// The longer runs holding a position a change moved are found as a split
// interval map finds them: the positions are cut into pieces at both ends of
// every run, each piece listing the runs covering it, and from each moved
// position the walk goes to its piece, tells the runs there, and goes on from
// the piece's end. A run read for the first time splits only the pieces
// holding its two ends and joins the lists of the pieces it covers. What a
// change costs so follows the pieces holding a moved position, the runs over
// them and the positions it reached, and what a run costs to add, the pieces
// it covers.
struct Observable::Runs {
  using Entry = std::map<PositionRun, EdgeLists>::value_type;
  using Pieces = std::map<std::int64_t, std::vector<Entry*>>;

  // A page holds enough positions that what it costs beside its list heads --
  // its node and the block holding a kind's heads -- is a small share of what
  // each position costs, and few enough that a page made for one position alone
  // stays small. A change answers for more at once, so all of a page's lie in
  // what it answers for.
  static constexpr std::int64_t kPositionsInAPage = 32;
  static_assert(kPositionsMarked % kPositionsInAPage == 0);
  using PositionLists =
      std::array<IntrusiveHList<WaitMembership>, kPositionsInAPage>;
  struct Page {
    ByEdge<std::unique_ptr<PositionLists>> kinds;
    // Which of its positions a wait has read, from the first of them on.
    PositionMarks read = 0;
  };
  using Pages = std::map<std::int64_t, Page>;
  // The pages, by the first position each holds over the positions a page
  // holds.
  Pages pages;

  std::map<PositionRun, EdgeLists> by_run;
  // Each piece, by where it begins, reaching to where the next one begins. The
  // last begins where the last run ends, and no run covers it.
  Pieces pieces;

  // The reactions waiting here, laid out for a change to walk: none until a
  // change is told after a wait last joined or was withdrawn. Only waits that
  // place a reaction with nothing asked are ever laid out. A reaction that has
  // ended may still be among them, which reaching it does not queue.
  std::unique_ptr<PositionReaders> readers;

  // Which of its page's positions `position` is, and which page that is.
  [[nodiscard]] static auto IndexInPage(std::int64_t position) -> std::size_t {
    return static_cast<std::uint64_t>(position) % kPositionsInAPage;
  }
  [[nodiscard]] static auto PageOf(std::int64_t position) -> std::int64_t {
    return (position - static_cast<std::int64_t>(IndexInPage(position))) /
           kPositionsInAPage;
  }

  [[nodiscard]] auto WaitsOn(PositionRun run, support::EventEdge edge)
      -> IntrusiveHList<WaitMembership>& {
    if (run.count == 1) {
      Page& page = pages[PageOf(run.first)];
      const std::size_t index = IndexInPage(run.first);
      page.read |= PositionMarks{1} << index;
      std::unique_ptr<PositionLists>& kind = page.kinds.For(edge);
      if (kind == nullptr) {
        kind = std::make_unique<PositionLists>();
      }
      return std::span(*kind)[index];
    }
    const auto [entry, made] = by_run.try_emplace(run);
    if (made && run.count > 0) {
      const auto past = PieceBeginningAt(EndOf(run));
      for (auto piece = PieceBeginningAt(run.first); piece != past; ++piece) {
        piece->second.push_back(&*entry);
      }
    }
    return entry->second.For(edge);
  }

  // Visits each list holding a wait, with the run its waits read.
  template <class Fn>
  void ForEachList(Fn fn) {
    for (const auto& [number, page] : pages) {
      const std::int64_t first = number * kPositionsInAPage;
      for (const support::EventEdge edge : kEveryEdge) {
        if (const std::unique_ptr<PositionLists>& lists = page.kinds.For(edge);
            lists != nullptr) {
          for (PositionMarks marks = page.read; marks != 0U;
               marks &= marks - 1U) {
            const int index = std::countr_zero(marks);
            IntrusiveHList<WaitMembership>& waits =
                std::span(*lists)[static_cast<std::size_t>(index)];
            if (!waits.Empty()) {
              fn(PositionRun{.first = first + index, .count = 1}, waits);
            }
          }
        }
      }
    }
    for (auto& [run, lists] : by_run) {
      lists.ForEachList(
          [&](IntrusiveHList<WaitMembership>& waits) { fn(run, waits); });
    }
  }

  // Has `tell` tell the waits on each run and each position `change` may be an
  // event for, once. Never folded into telling a node, which every write a wait
  // watches goes through and most with no run to walk; the walk's registers
  // would otherwise be saved on each.
  template <class Tell>
  [[gnu::noinline]] void TellMoved(const Change& change, const Tell& tell) {
    TellMovedPositions(change, tell);
    TellMovedRuns(change, tell);
  }

  template <class Tell>
  void TellMovedPositions(const Change& change, const Tell& tell) {
    if (pages.empty()) {
      return;
    }
    const PositionRun reached = change.Reached();
    const std::int64_t end = EndOf(reached);
    for (auto page = pages.lower_bound(PageOf(reached.first));
         page != pages.end(); ++page) {
      const std::int64_t first = page->first * kPositionsInAPage;
      if (first >= end) {
        return;
      }
      for (const support::EventEdge edge : kEveryEdge) {
        const std::unique_ptr<PositionLists>& lists =
            page->second.kinds.For(edge);
        if (lists == nullptr) {
          continue;
        }
        for (PositionMarks events =
                 change.EventsIn(first, page->second.read, edge);
             events != 0U; events &= events - 1U) {
          IntrusiveHList<WaitMembership>& waits = std::span(
              *lists)[static_cast<std::size_t>(std::countr_zero(events))];
          if (!waits.Empty()) {
            tell(waits);
          }
        }
      }
      // Nothing the change reached lies past this page, so the next one, which
      // costs a step through the tree, is not looked for.
      if (end - first <= kPositionsInAPage) {
        return;
      }
    }
  }

  // The piece beginning at `position`, made by splitting the piece holding it
  // where it does not begin there; both halves are covered by the runs that
  // covered the whole.
  auto PieceBeginningAt(std::int64_t position) -> Pieces::iterator {
    const auto after = pieces.upper_bound(position);
    if (after == pieces.begin()) {
      return pieces.emplace_hint(after, position, std::vector<Entry*>{});
    }
    const auto holding = std::prev(after);
    if (holding->first == position) {
      return holding;
    }
    return pieces.emplace_hint(after, position, holding->second);
  }

  template <class Tell>
  void TellMovedRuns(const Change& change, const Tell& tell) {
    if (pieces.empty()) {
      return;
    }
    const PositionRun reached = change.Reached();
    ForEachMovedPiece(
        change, std::max(pieces.begin()->first, reached.first),
        std::min(pieces.rbegin()->first, EndOf(reached)),
        [&](std::int64_t moved, std::int64_t last_moved) {
          const auto past = pieces.upper_bound(moved);
          for (Entry* const entry : std::prev(past)->second) {
            // A run holding the position moved before has been told.
            if (last_moved < entry->first.first) {
              TellPart(entry->second, entry->first.first, change, tell);
            }
          }
          return past->first;
        });
  }

  // Lays the reactions waiting here out, each wait being one that places its
  // reaction with nothing asked.
  void LayOutReaders() {
    std::vector<PositionReaders::Reader> waiting;
    ForEachList([&](PositionRun run, IntrusiveHList<WaitMembership>& waits) {
      waits.ForEach([&](WaitMembership& membership) {
        waiting.push_back(
            {.run = run, .edge = membership.edge, .wait = &membership});
      });
    });
    readers = std::make_unique<PositionReaders>(std::move(waiting));
  }
};

// What has `tell` tell each list of waits a change is an event for.
template <class Tell>
struct Observable::EachList {
  Tell tell;

  explicit EachList(Tell each) : tell(std::move(each)) {
  }

  void operator()(IntrusiveHList<WaitMembership>& waits) const {
    tell(waits);
  }

  void TellReachedAlone(Runs& runs, const Change& change) const {
    runs.TellMoved(change, tell);
  }
};

namespace {

// The one element or member `step` reaches, as a change names positions.
auto Only(std::uint32_t step) -> PositionRun {
  return {.first = step, .count = 1};
}

// Puts `reaction`, which a change reached and which that alone wakes, behind
// what `woken` has placed, unless it waits to run or runs already. `reached_by`
// names the wait of it that was reached, asked only where the run is counted.
template <class ReachedBy>
void PlaceReached(
    Reaction& reaction, RunQueue::BackInserter& woken, ReachedBy reached_by) {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.memberships_reached;
  }
  if (!reaction.ReachedAlone()) {
    return;
  }
  woken.Push(reaction);
  if constexpr (kKeepsStatistics) {
    KeptWork& kept = TheKeptWork();
    ++kept.counts.executions_woken;
    ++kept.WorkOf(reaction).woken;
    reaction.CountWokenThrough(reached_by());
  }
}

}  // namespace

Observable::ObserverRecord::ObserverRecord() = default;
Observable::ObserverRecord::~ObserverRecord() = default;

Observable::Observers::Observers() {
  std::construct_at(RoomOfTheList());
}

Observable::Observers::~Observers() {
  if (InARecord()) {
    const std::unique_ptr<ObserverRecord> ends(&Record());
  } else {
    std::destroy_at(&OnlyReachedAlone());
  }
}

auto Observable::Observers::EnsureRecord() -> ObserverRecord& {
  if (!InARecord()) {
    PutIn(std::make_unique<ObserverRecord>());
  }
  Record().stays = true;
  return Record();
}

void Observable::Observers::KeepTakeovers(
    std::unique_ptr<VariableTakeovers> takeovers) {
  EnsureRecord().takeovers = std::move(takeovers);
  word_ = std::bit_cast<Word>(
      std::bit_cast<std::uintptr_t>(word_) | kTakenOverMark);
}

void Observable::Observers::SetShowsPreponed(bool shows) {
  const auto word = std::bit_cast<std::uintptr_t>(word_);
  word_ = std::bit_cast<Word>(
      shows ? word | kShowsPreponedMark : word & ~kShowsPreponedMark);
}

void Observable::Observers::PutIn(RecordAside record) {
  record->reached_alone.Append(OnlyReachedAlone());
  std::destroy_at(&OnlyReachedAlone());
  word_ = std::bit_cast<Word>(
      std::bit_cast<std::uintptr_t>(record.release()) | kRecordMark);
}

auto Observable::Observers::TakeOut() -> RecordAside {
  RecordAside record(&Record());
  std::construct_at(RoomOfTheList());
  OnlyReachedAlone().Append(record->reached_alone);
  return record;
}

Observable::Observable() = default;
Observable::~Observable() = default;

void Observable::KeepTakeovers(std::unique_ptr<VariableTakeovers> takeovers) {
  observers_.KeepTakeovers(std::move(takeovers));
}

void Observable::WakeReachedAlone() {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.changes_told;
  }
  RuntimeEffects& effects = CurrentRuntime();
  effects.CountChangeTold();
  PlaceEach(effects, observers_.OnlyReachedAlone());
}

void Observable::KeepWhenChanged() {
  observers_.EnsureRecord().keeps_when_changed = true;
}

auto Observable::ChangedAt(WritesTold told) const noexcept -> std::uint64_t {
  if (!observers_.InARecord()) {
    return 0;
  }
  const ObserverRecord& record = observers_.Record();
  switch (told) {
    case WritesTold::kEach:
      return record.changed_at;
    case WritesTold::kNetChangePerInterval:
      return record.accumulator != nullptr ? record.accumulator->changed_at : 0;
  }
  std::unreachable();
}

void Observable::ForgetChanges() {
  if (!observers_.InARecord()) {
    return;
  }
  ObserverRecord& record = observers_.Record();
  record.changed_at = 0;
  if (record.accumulator != nullptr) {
    IntervalAccumulator& accumulator = *record.accumulator;
    accumulator.changed_at = 0;
    accumulator.parts.clear();
    accumulator.bits.clear();
    accumulator.Unlink();
  }
}

void Observable::CarryWhenChanged(const Observable& left) {
  if (!left.observers_.InARecord()) {
    return;
  }
  const ObserverRecord& from = left.observers_.Record();
  if (!from.keeps_when_changed) {
    return;
  }
  KeepWhenChanged();
  ObserverRecord& to = observers_.Record();
  to.changed_at = std::max(to.changed_at, from.changed_at);
  if (from.accumulator != nullptr) {
    IntervalAccumulator& accumulator = EnsureAccumulator();
    accumulator.changed_at =
        std::max(accumulator.changed_at, from.accumulator->changed_at);
  }
}

auto Observable::EnsureAccumulator() -> IntervalAccumulator& {
  ObserverRecord& record = observers_.EnsureRecord();
  if (record.accumulator == nullptr) {
    record.accumulator = std::make_unique<IntervalAccumulator>();
    record.accumulator->place = this;
  }
  return *record.accumulator;
}

// The updates are enrolled ahead of every reaction, so the walk queues them
// first, each ahead of what the queue holds, and what is left once it meets a
// reaction is reactions, pushed onto the queue's back one after another. The
// reactions that write the place and are away from some input come first too:
// each waits for every input again, one of which may be this very place, so the
// walk begins again after it, an update already queued staying where it is.
void Observable::PlaceEach(
    RuntimeEffects& effects, IntrusiveHList<WaitMembership>& enrolled) {
  const auto first_reaction = [&](IntrusiveHList<WaitMembership>& waits) {
    return waits.ForEachWhile([&](WaitMembership& membership) {
      auto* const update = membership.observer.GetIf<Fanout>();
      if (update == nullptr) {
        return false;
      }
      if constexpr (kKeepsStatistics) {
        ++TheKeptWork().counts.memberships_reached;
      }
      update->Reached(effects);
      return true;
    });
  };
  IntrusiveHList<WaitMembership>* waits = &enrolled;
  WaitMembership* first = first_reaction(*waits);
  while (first != nullptr && first->reads.IsEmpty()) [[unlikely]] {
    first->observer.GetIf<Reaction>()->OutputChanged(effects, *first);
    // A wait taken up again may be the first this place keeps a record for,
    // which the list then lies in.
    waits = &observers_.ReachedAlone();
    first = first_reaction(*waits);
  }
  if (first == nullptr) {
    return;
  }
  RunQueue::BackInserter woken =
      effects.WokenQueueIn(kRegionOfReachedAlone).PlaceInOrder();
  waits->ForEachFrom(*first, [&](WaitMembership& membership) {
    membership.reached_since_asked = true;
    PlaceReached(
        *membership.observer.GetIf<Reaction>(), woken,
        [&] -> const WaitMembership& { return membership; });
  });
}

// What tells each wait a change is an event for. The reactions a change of a
// run reaches alone are laid out for it to walk, but only once time has
// advanced: until then waits are enrolled between one change and the next, and
// a layout would answer for few changes.
struct Observable::EachWait {
  RuntimeEffects* effects;
  // Whether the open interval accumulated the write that made the change.
  bool accumulated;

  void operator()(IntrusiveHList<WaitMembership>& waits) const {
    effects->TellChange(waits, accumulated);
  }

  // Kept out of the telling of a place whose parts none of these reads, which
  // then pays nothing for it.
  [[gnu::noinline]] void TellReachedAlone(
      Runs& runs, const Change& change) const {
    if (runs.readers == nullptr) [[unlikely]] {
      TellReachedAloneUnlaid(runs, change);
      return;
    }
    TellLaidOut(*runs.readers, change);
  }

 private:
  void TellLaidOut(const PositionReaders& readers, const Change& change) const {
    RunQueue::BackInserter woken =
        effects->WokenQueueIn(kRegionOfReachedAlone).PlaceInOrder();
    readers.ForEachReached(change, [&](Reaction& reaction, std::uint32_t at) {
      PlaceReached(reaction, woken, [&] -> const WaitMembership& {
        return readers.WaitOf(at);
      });
    });
  }

  // The same where no layout stands: one is made, once time has advanced.
  [[gnu::noinline]] void TellReachedAloneUnlaid(
      Runs& runs, const Change& change) const {
    if (effects->Now() == 0) {
      runs.TellMoved(change, *this);
      return;
    }
    runs.LayOutReaders();
    TellLaidOut(*runs.readers, change);
  }
};

auto Observable::NodeOf(const PartPath& at) const -> Node* {
  if (!observers_.InARecord()) {
    return nullptr;
  }
  Node* node = &observers_.Record().root;
  for (const std::uint32_t step : at.Steps()) {
    if (node->children == nullptr) {
      return nullptr;
    }
    const auto child = node->children->by_step.find(step);
    if (child == node->children->by_step.end()) {
      return nullptr;
    }
    node = &child->second;
  }
  return node;
}

auto Observable::EnsureNodeOf(const PartPath& at) -> Node& {
  Node* node = &observers_.EnsureRecord().root;
  for (const std::uint32_t step : at.Steps()) {
    if (node->children == nullptr) {
      node->children = std::make_unique<Children>();
    }
    node = &node->children->by_step[step];
  }
  return *node;
}

// Has `tell` tell the waits at `node` of `change`, what happened to its part:
// the waits on all of it, where the change reached anything, and the waits on
// each run holding a position it may have changed.
template <class Tell>
inline void Observable::TellNode(
    Node& node, const Change& change, const Tell& tell) {
  if (!node.whole.Empty() && !change.ReachesNothing()) {
    TellPart(node.whole, 0, change, tell);
  }
  // The processes waiting together for an edge are among the first.
  if (node.runs != nullptr) {
    node.runs->TellMoved(change, tell);
  }
  if (node.runs_reached_alone != nullptr) {
    tell.TellReachedAlone(*node.runs_reached_alone, change);
  }
}

// Has `tell` tell the waits the change is an event for: those on the part at
// `at`, on each part holding it, and on each part inside it, `change` being
// what happened to the part. Each part holding it is told which of its elements
// or members that was, and each part inside it what the change says became of
// that part, a part it shows unchanged and everything inside that part passed
// over.
template <class Tell>
void Observable::TellAround(
    const PartPath& at, const Change& change, const Tell& tell) {
  if (!observers_.InARecord()) {
    return;
  }
  Node* node = &observers_.Record().root;
  for (const std::uint32_t step : at.Steps()) {
    TellNode(*node, Change::Elements(Only(step)), tell);
    if (node->children == nullptr) {
      return;
    }
    const auto child = node->children->by_step.find(step);
    if (child == node->children->by_step.end()) {
      return;
    }
    node = &child->second;
  }
  TellNode(*node, change, tell);
  if (node->children != nullptr) {
    TellInside(*node, change, tell);
  }
}

// Tells the waits on each part inside `holding`, which a part watched below
// it makes, `change` being what happened to `holding`.
template <class Tell>
void Observable::TellInside(
    Node& holding, const Change& change, const Tell& tell) {
  for (auto& [step, inside] : holding.children->by_step) {
    if (const std::optional<Change> deeper = change.Inside(step)) {
      TellNode(inside, *deeper, tell);
      if (inside.children != nullptr) {
        TellInside(inside, *deeper, tell);
      }
    }
  }
}

auto Observable::WatchedInside(const PartPath& at) const -> bool {
  const Node* const node = NodeOf(at);
  return node != nullptr &&
         (!node->OnlyWhole() || node->whole.WaitsForAnEdge());
}

void Observable::TellChange(
    RuntimeEffects& effects, const PartPath& written, const Change& change,
    bool accumulated) {
  effects.CountChangeTold();
  // Before any is told, since one told may ask when the place changed.
  if (observers_.InARecord() && observers_.Record().keeps_when_changed &&
      ReachesThePlace(written, change)) {
    ObserverRecord& record = observers_.Record();
    record.changed_at = effects.ChangesTold();
    if (!accumulated && record.accumulator != nullptr) {
      record.accumulator->changed_at = effects.ChangesTold();
    }
  }
  if (IntrusiveHList<WaitMembership>& alone = observers_.ReachedAlone();
      !alone.Empty() && ReachesThePlace(written, change)) {
    PlaceEach(effects, alone);
  }
  const EachWait tell{.effects = &effects, .accumulated = accumulated};
  // A path that ends inexactly says only that the write landed somewhere
  // inside the part it names.
  if (written.IsInexact()) {
    TellAround(written, Change::Whole(), tell);
    return;
  }
  TellAround(written, change, tell);
}

auto Observable::EveryWaitReadsTheWhole() const noexcept -> bool {
  return EveryWaitOnAPartIsReachedAlone() &&
         observers_.Record().root.runs_reached_alone == nullptr;
}

void Observable::WakeEveryWait(RuntimeEffects& effects) {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.changes_told;
  }
  effects.CountChangeTold();
  ObserverRecord& record = observers_.Record();
  // Before any is told, since one told may ask when the place changed.
  if (record.keeps_when_changed) {
    record.changed_at = effects.ChangesTold();
  }
  if (!record.reached_alone.Empty()) {
    PlaceEach(effects, record.reached_alone);
  }
  if (!record.root.whole.Empty()) {
    effects.WakeEach(record.root.whole.For(support::EventEdge::kAnyChange));
  }
}

auto Observable::EveryWaitOnAPartIsReachedAlone() const noexcept -> bool {
  const ObserverRecord& record = observers_.Record();
  return record.root.runs == nullptr && record.root.children == nullptr &&
         !record.root.whole.WaitsForAnEdge() && record.accumulator == nullptr;
}

auto Observable::EveryWaitIsReachedAlone() const noexcept -> bool {
  return EveryWaitOnAPartIsReachedAlone() &&
         observers_.Record().root.whole.Empty();
}

void Observable::PlaceReadersOfMoved(
    RuntimeEffects& effects, const Change& change) {
  if (const std::unique_ptr<Runs>& runs =
          observers_.Record().root.runs_reached_alone;
      runs != nullptr) {
    // No wait here is told per interval.
    const EachWait tell{.effects = &effects, .accumulated = false};
    tell.TellReachedAlone(*runs, change);
  }
}

void Observable::TellIntervalChange(
    RuntimeEffects& effects, const PartPath& at, const Change& change) {
  if (ObserverRecord& record = observers_.Record();
      record.keeps_when_changed && ReachesThePlace(at, change)) {
    record.accumulator->changed_at = effects.ChangesTold();
  }
  // Each write of the interval told what is reached alone as it landed.
  TellAround(at, change, EachList([&](IntrusiveHList<WaitMembership>& waits) {
               effects.TellIntervalChange(waits);
             }));
}

void Observable::Enrol(const VariablePart& part, WaitMembership& membership) {
  const std::optional<QueuedByReaching> queued = membership.WokenByReaching();
  // The names a change gives are given before what else it wakes runs, so an
  // update is told ahead of every wait it shares a list with. So are the
  // processes that wait together for an edge, which only read storage and
  // schedule updates: they then read it as it was before any process of that
  // list writes it, where LRM 4.7 allows either. A reaction told of a change of
  // what it writes goes first too, so whoever tells a list finds it at the
  // front.
  const auto told_first = Overloaded{
      [&](const Reaction*) { return membership.reads.IsEmpty(); },
      [](const Fanout*) { return true; },
      [](const ClockedEdge*) { return true; }};
  const bool goes_first = queued.has_value() && std::visit(told_first, *queued);
  const bool of_any_change = part.path.IsWhole() && !part.run.has_value() &&
                             !support::IsAnEdge(membership.edge);
  const bool reached_alone = IsReachedAlone(membership);
  // An update is among what is reached alone only where the whole place is what
  // it gives.
  const bool is_a_reaction =
      queued.has_value() && std::holds_alternative<Reaction*>(*queued);
  const auto enrolled_in = [&] -> IntrusiveHList<WaitMembership>& {
    if (reached_alone && of_any_change) {
      return observers_.ReachedAlone();
    }
    Node& node = EnsureNodeOf(part.path);
    if (!part.run.has_value()) {
      return node.whole.For(membership.edge);
    }
    std::unique_ptr<Runs>& runs =
        reached_alone && is_a_reaction && !membership.reads.IsEmpty()
            ? node.runs_reached_alone
            : node.runs;
    if (runs == nullptr) {
      runs = std::make_unique<Runs>();
    }
    runs->readers = nullptr;
    return runs->WaitsOn(*part.run, membership.edge);
  };
  IntrusiveHList<WaitMembership>& waits = enrolled_in();
  if (ToldPerInterval(membership)) {
    EnsureAccumulator();
  }
  if (goes_first) {
    waits.PushFront(membership);
  } else {
    waits.PushBack(membership);
  }
}

auto Observable::IsReachedAlone(const WaitMembership& membership) -> bool {
  return !ToldPerInterval(membership) && IsPlacedByBeingTold(membership);
}

// The reactions reached alone are all placed in one queue, so one woken into
// another is told as every other wait is.
auto Observable::IsPlacedByBeingTold(const WaitMembership& membership) -> bool {
  const std::optional<QueuedByReaching> queued = membership.WokenByReaching();
  if (!queued.has_value()) {
    return false;
  }
  return std::visit(
      Overloaded{
          [](const Reaction* reaction) {
            return reaction->RegionWokenIn() == kRegionOfReachedAlone;
          },
          [](const Fanout*) { return true; },
          [](const ClockedEdge*) { return false; }},
      *queued);
}

void Observable::Withdraw(
    const VariablePart& part, WaitMembership& membership) {
  membership.Unlink();
  if (Node* const node = NodeOf(part.path);
      node != nullptr && node->runs_reached_alone != nullptr) {
    node->runs_reached_alone->readers = nullptr;
  }
}

namespace {

// No part kept lies in another, so a kept part holding `at` is the last one
// ordered no later than it: any between the two would lie in the first. An
// inexact path keeps the steps it has, so a part holding it is found the same
// way.
auto Holds(const std::vector<PartOriginalAt>& parts, const PartPath& at)
    -> bool {
  const auto at_or_before =
      std::ranges::upper_bound(parts, at, ByStep{}, &PartOriginalAt::at);
  return at_or_before != parts.begin() &&
         std::prev(at_or_before)->at.IsPrefixOf(at);
}

// The entries of `entries` at the part `at` and inside it, which come right
// after it.
template <class Entry>
auto Inside(std::vector<Entry>& entries, const PartPath& at) {
  const auto inside =
      std::ranges::lower_bound(entries, at, ByStep{}, &Entry::at);
  auto past_inside = inside;
  while (past_inside != entries.end() && at.IsPrefixOf(past_inside->at)) {
    ++past_inside;
  }
  return std::ranges::subrange(inside, past_inside);
}

// Puts back the originals of `parts` and `bits`, none lying in another;
// `TakeOut` takes them out again.
template <class Parts, class Bits>
void PutBack(Parts& parts, Bits& bits) {
  for (const PartOriginalAt& entry : parts) {
    entry.original->Exchange();
  }
  for (BitsOriginalAt& entry : bits) {
    entry.bits.Exchange();
  }
}
template <class Parts, class Bits>
void TakeOut(Parts& parts, Bits& bits) {
  for (BitsOriginalAt& entry : bits) {
    entry.bits.Exchange();
  }
  for (const PartOriginalAt& entry : parts) {
    entry.original->Exchange();
  }
}

// Keeps the original of the part at `at`, an exact path, in `kept`, which
// holds none of a part holding it, in bytes `storage` hands out. The originals
// of the parts and bits inside it are what they held before they were first
// modified, so they are put back while this part is copied and taken out again
// after, and the part's original takes their place.
void KeepIn(
    IntervalAccumulator& kept, const PartPath& at, CopyOriginal copy,
    EffectStorage& storage) {
  const auto parts = Inside(kept.parts, at);
  const auto bits = Inside(kept.bits, at);
  OwnedOriginal original = [&] {
    PutBack(parts, bits);
    const ScopeExit take_out([&] { TakeOut(parts, bits); });
    return copy(storage);
  }();
  kept.bits.erase(bits.begin(), bits.end());
  kept.parts.insert(
      kept.parts.erase(parts.begin(), parts.end()),
      PartOriginalAt{.at = at, .original = std::move(original)});
}

// Keeps what the bits `bits` of the integral value at `at`, whose words `live`
// names, held, in the entry `kept` has for that value. Two values an inexact
// path reaches can share its steps, so the entry is the one at those steps
// over the same words.
void KeepBitsIn(
    IntervalAccumulator& kept, const PartPath& at, value::IntegralView live,
    value::BitPositions bits) {
  auto entry =
      std::ranges::lower_bound(kept.bits, at, ByStep{}, &BitsOriginalAt::at);
  while (entry != kept.bits.end() && entry->at == at &&
         entry->bits.Live() != live.value.data()) {
    ++entry;
  }
  if (entry == kept.bits.end() || entry->at != at) {
    entry = kept.bits.insert(
        entry, BitsOriginalAt{.at = at, .bits = BitsOriginal(live)});
  }
  entry->bits.Keep(bits);
}

// Whether the open interval accumulated a modification of the part at
// `at` of the place `accumulator` keeps originals for, `keep` keeping the
// part's original where no part holding it is kept yet. The place is on the
// interval's list exactly while it keeps something, so it is put there by the
// first original it keeps. Only the execution of a process whose updates
// coalesce opens an interval; any other modification is told as it lands.
template <class Keep>
auto AccumulateAt(
    IntervalAccumulator& accumulator, RuntimeEffects& effects,
    const PartPath& at, Keep keep) -> bool {
  if (!effects.IntervalOpen()) {
    return false;
  }
  if (at.IsInexact()) {
    return Holds(accumulator.parts, at);
  }
  if (!Holds(accumulator.parts, at)) {
    const bool first = accumulator.Empty();
    keep();
    if (first) {
      effects.JoinInterval(accumulator);
    }
  }
  return true;
}

}  // namespace

// Processes are asked for only by an edge's turn, which nothing walking the
// waits of a place runs.
void Observable::TellBeforeActedOn(UsedPlace& used) {
  if (!observers_.InARecord()) {
    RecordAside record = used.TakeAside();
    if (record == nullptr) {
      record = std::make_unique<ObserverRecord>();
    }
    observers_.PutIn(std::move(record));
  }
  observers_.Record().to_tell = &used;
}

void Observable::TellUsers() {
  UsedPlace& used = *std::exchange(observers_.Record().to_tell, nullptr);
  if (!observers_.Record().stays) {
    used.HoldAside(observers_.TakeOut());
  }
  used.TellUsers();
}

auto Observable::StopShowingPreponed() -> PreponedSnapshot* {
  PreponedSnapshot* const preponed = observers_.Record().preponed.get();
  if (preponed != nullptr) {
    observers_.SetShowsPreponed(false);
  }
  return preponed;
}

auto Observable::KeepOriginals(const PartPath& at, CopyOriginal copy) -> bool {
  RuntimeEffects& effects = CurrentRuntime();
  if (PreponedSnapshot* const preponed = StopShowingPreponed()) {
    preponed->BeforeModify(at, effects.Now());
  }
  IntervalAccumulator* const accumulator =
      observers_.Record().accumulator.get();
  if (accumulator == nullptr) {
    return false;
  }
  return AccumulateAt(*accumulator, effects, at, [&] {
    KeepIn(*accumulator, at, copy, effects.StorageForEffects());
  });
}

void Observable::KeepPreponed(const PartPath& at) {
  StopShowingPreponed()->BeforeModify(at, CurrentRuntime().Now());
}

auto Observable::BeforeModifyBits(
    const PartPath& at, value::IntegralView live, value::BitPositions bits)
    -> bool {
  if (!KeepsOriginals()) {
    return false;
  }
  RuntimeEffects& effects = CurrentRuntime();
  if (PreponedSnapshot* const preponed = StopShowingPreponed()) {
    preponed->BeforeModifyBits(at, bits, effects.Now());
  }
  IntervalAccumulator* const accumulator =
      observers_.Record().accumulator.get();
  if (accumulator == nullptr) {
    return false;
  }
  return AccumulateAt(*accumulator, effects, at, [&] {
    KeepBitsIn(*accumulator, at, live, bits);
  });
}

void Observable::ArmSampling(const value::ValueType& type, const void* live) {
  ObserverRecord& record = observers_.EnsureRecord();
  if (record.preponed != nullptr) {
    return;
  }
  record.preponed = PreponedSnapshot::Make(type, live, std::nullopt);
  observers_.SetShowsPreponed(true);
}

void Observable::ArmSampling(
    const value::ValueType& type, void* live,
    base::FunctionRef<void()> show_default) {
  ObserverRecord& record = observers_.EnsureRecord();
  if (record.preponed != nullptr) {
    return;
  }
  const value::KeptCopy shown(type, live);
  show_default();
  record.preponed = PreponedSnapshot::Make(type, live, CurrentRuntime().Now());
  type.Assign(live, shown.Bytes());
}

void Observable::AnswerPreponed(const void* preponed, SimTime now) {
  StopShowingPreponed()->Answer(preponed, now);
}

namespace {

// What a sampled read of the place lying at `live` answers before anything
// armed it. Kept apart from the read every armed place answers, so that read
// builds no exception and needs no frame of its own.
[[gnu::cold]] [[gnu::noinline]] auto PreponedBeforeArming(const void* live)
    -> const void* {
  // An initializer may read a variable before the design arms it, and then no
  // time slot has begun, so no Preponed region either: the default sampled
  // value is what its declaration assigns (LRM 16.5.1), which the cell holds
  // once that declaration has run, as any other read during initialization
  // finds it (LRM 10.5).
  if (!CurrentRuntime().SimulationStarted()) {
    return live;
  }
  throw InternalError(
      "Observable: a sampled value was asked of a place nothing armed to "
      "answer for one -- please report this as a bug");
}

}  // namespace

auto Observable::Preponed(const void* live) -> const void* {
  if (observers_.ShowsPreponed()) [[likely]] {
    return live;
  }
  if (!Sampled()) [[unlikely]] {
    return PreponedBeforeArming(live);
  }
  const PreponedSnapshot& kept = *observers_.Record().preponed;
  const SimTime now = CurrentRuntime().Now();
  observers_.SetShowsPreponed(!kept.AnswersFor(now));
  return kept.Preponed(live, now);
}

void Observable::ForEachEnrolled(
    base::FunctionRef<void(const VariablePart&, WaitMembership&)> visit) {
  const auto visit_at = [&](const VariablePart& part) {
    return
        [&visit, part](WaitMembership& membership) { visit(part, membership); };
  };
  const auto visit_node = [&](const PartPath& path, Node& node) {
    node.whole.ForEachList([&](IntrusiveHList<WaitMembership>& waits) {
      waits.ForEach(visit_at(VariablePart{.path = path, .run = std::nullopt}));
    });
    node.ForEachRuns([&](Runs& runs) {
      runs.ForEachList(
          [&](PositionRun run, IntrusiveHList<WaitMembership>& waits) {
            waits.ForEach(visit_at(VariablePart{.path = path, .run = run}));
          });
    });
  };
  const auto visit_under = [&](const auto& self, const PartPath& parent,
                               Children* children) -> void {
    if (children == nullptr) {
      return;
    }
    for (auto& [step, node] : children->by_step) {
      const PartPath path = parent.Join(PartPath::Child(step));
      visit_node(path, node);
      self(self, path, node.children.get());
    }
  };
  const PartPath whole{};
  observers_.ReachedAlone().ForEach(
      visit_at(VariablePart{.path = whole, .run = std::nullopt}));
  if (!observers_.InARecord()) {
    return;
  }
  Node& root = observers_.Record().root;
  visit_node(whole, root);
  visit_under(visit_under, whole, root.children.get());
}

void Observable::ForEachWaitListReachedBy(
    const VariablePart& written, base::FunctionRef<void(WaitsReached)> visit) {
  if (written.path.IsWhole() && !written.run.has_value()) {
    if (observers_.InARecord()) {
      visit(WholePlace{.place = this});
    } else {
      // Every wait stands in one list, which is then the whole itself.
      ForEachWaitList(visit);
    }
    return;
  }
  const Change change =
      Change::OfAnyWrite(written.path.IsInexact() ? std::nullopt : written.run);
  const auto visit_list = [&](IntrusiveHList<WaitMembership>& waits) {
    visit(&waits);
  };
  if (IntrusiveHList<WaitMembership>& alone = observers_.ReachedAlone();
      !alone.Empty() && ReachesThePlace(written.path, change)) {
    visit_list(alone);
  }
  TellAround(written.path, change, EachList(visit_list));
}

void Observable::ForEachWaitList(base::FunctionRef<void(WaitsReached)> visit) {
  const auto visit_list = [&](IntrusiveHList<WaitMembership>& waits) {
    visit(&waits);
  };
  if (IntrusiveHList<WaitMembership>& alone = observers_.ReachedAlone();
      !alone.Empty()) {
    visit_list(alone);
  }
  if (!observers_.InARecord()) {
    return;
  }
  const auto visit_node = [&](const auto& self, Node& node) -> void {
    node.whole.ForEachList(visit_list);
    node.ForEachRuns([&](Runs& runs) {
      runs.ForEachList([&](PositionRun, IntrusiveHList<WaitMembership>& waits) {
        visit_list(waits);
      });
    });
    if (node.children != nullptr) {
      for (auto& [step, inside] : node.children->by_step) {
        self(self, inside);
      }
    }
  };
  visit_node(visit_node, observers_.Record().root);
}

}  // namespace lyra::runtime

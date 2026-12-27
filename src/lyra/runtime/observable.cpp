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
#include <tuple>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/clocked_processes.hpp"
#include "lyra/runtime/fanout.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/part_waits.hpp"
#include "lyra/runtime/preponed_snapshot.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/scope_exit.hpp"
#include "lyra/runtime/time_slot.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/kept_copy.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

// The nodes one step below a part, by the step that reaches each. A node stays
// where it is made, since the waits enrolled at it point into it.
struct Observable::Children {
  std::map<std::uint32_t, Node> by_step;
};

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
// share of the positions it holds. A change goes from each position it moved
// that a wait has read to the next, finding the next one read in the page's
// marks and asking the change only from there, so what it costs follows the
// positions read that it moved and the pages holding them.
//
// The longer runs holding a position a change moved are found as a split
// interval map finds them: the positions are cut into pieces at both ends of
// every run, each piece listing the runs covering it, and from each moved
// position the walk goes to its piece, tells the runs there, and goes on from
// the piece's end. A run read for the first time splits only the pieces
// holding its two ends and joins the lists of the pieces it covers. What a
// change costs so follows the pieces holding a moved position and the runs
// over them, and what a run costs to add, the pieces it covers.
struct Observable::Runs {
  using Entry = std::map<PositionRun, EdgeLists>::value_type;
  using Pieces = std::map<std::int64_t, std::vector<Entry*>>;

  // Which of a page's positions a wait has read, a bit for each, so a page
  // holds as many positions as the mark has bits. A page holds enough of them
  // that what it costs beside its list heads -- its node and the block holding
  // a kind's heads -- is a small share of what each position costs.
  using ReadMarks = std::uint32_t;
  static constexpr std::int64_t kPositionsPerPage =
      std::numeric_limits<ReadMarks>::digits;
  using PositionLists =
      std::array<IntrusiveHList<WaitMembership>, kPositionsPerPage>;
  struct Page {
    ByEdge<std::unique_ptr<PositionLists>> kinds;
    ReadMarks read = 0;
  };
  using Pages = std::map<std::int64_t, Page>;
  // The pages, by the first position each holds over the positions a page
  // holds.
  Pages pages;

  std::map<PositionRun, EdgeLists> by_run;
  // Each piece, by where it begins, reaching to where the next one begins. The
  // last begins where the last run ends, and no run covers it.
  Pieces pieces;

  // Where `position` stands in the page holding it.
  [[nodiscard]] static auto IndexInPage(std::int64_t position) -> std::size_t {
    return static_cast<std::uint64_t>(position) % kPositionsPerPage;
  }
  [[nodiscard]] static auto PageOf(std::int64_t position) -> std::int64_t {
    return (position - static_cast<std::int64_t>(IndexInPage(position))) /
           kPositionsPerPage;
  }

  [[nodiscard]] auto WaitsOn(PositionRun run, support::EventEdge edge)
      -> IntrusiveHList<WaitMembership>& {
    if (run.count == 1) {
      Page& page = pages[PageOf(run.first)];
      const std::size_t index = IndexInPage(run.first);
      page.read |= static_cast<ReadMarks>(1U << index);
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

  // The waits of each kind `page` keeps on the position at `index` in it.
  [[nodiscard]] static auto AtIndex(const Page& page, std::size_t index)
      -> PartWaits {
    ByEdge<IntrusiveHList<WaitMembership>*> lists;
    for (const support::EventEdge edge : kEveryEdge) {
      if (const std::unique_ptr<PositionLists>& kind = page.kinds.For(edge);
          kind != nullptr) {
        lists.For(edge) = &std::span(*kind)[index];
      }
    }
    return PartWaits(lists);
  }

  [[nodiscard]] static auto FirstPositionOf(Pages::const_iterator page)
      -> std::int64_t {
    return page->first * kPositionsPerPage;
  }

  // The first position at or after `from` a wait has read, with the page
  // holding it, searched from `page` on, which holds `from` or lies past it;
  // the end of the pages where there is none. Every page holds a position a
  // wait has read, so the search goes past one page at most. A page lying past
  // `from` is searched whole, which is told apart by comparing, since `from`
  // may lie any distance before it.
  [[nodiscard]] auto NextRead(Pages::iterator page, std::int64_t from)
      -> std::pair<Pages::iterator, std::int64_t> {
    for (; page != pages.end(); ++page) {
      const std::int64_t first = FirstPositionOf(page);
      const std::int64_t skipped = from > first ? from - first : 0;
      // `from` lies at most one past the page, so the shift stays below the
      // width of the mask it is made in.
      static_assert(
          kPositionsPerPage < std::numeric_limits<std::uint64_t>::digits);
      const std::uint64_t read =
          page->second.read & (~std::uint64_t{0} << skipped);
      if (read != 0U) {
        return {page, first + std::countr_zero(read)};
      }
    }
    return {pages.end(), 0};
  }

  // Visits each position some wait reads alone, in order, with its waits.
  template <class Fn>
  void ForEachPosition(Fn fn) {
    for (auto [page, at] =
             NextRead(pages.begin(), std::numeric_limits<std::int64_t>::min());
         page != pages.end(); std::tie(page, at) = NextRead(page, at + 1)) {
      const PartWaits waits = AtIndex(page->second, IndexInPage(at));
      if (!waits.Empty()) {
        fn(at, waits);
      }
    }
  }

  // The position past the last a wait has read, of a part with a page.
  [[nodiscard]] auto PastRead() const -> std::int64_t {
    const auto last = std::prev(pages.end());
    return FirstPositionOf(last) +
           std::bit_width(static_cast<unsigned>(last->second.read));
  }

  // Has `tell` tell the waits on each run and each position `change` may have
  // changed, once, with the run's first position: its least significant bit,
  // where its positions are bits. Never folded into telling a node, which every
  // write a wait watches goes through and most with no run to walk; the walk's
  // registers would otherwise be saved on each.
  template <class Tell>
  [[gnu::noinline]] void TellMoved(const Change& change, const Tell& tell) {
    TellMovedPositions(change, tell);
    TellMovedRuns(change, tell);
  }

  template <class Tell>
  void TellMovedPositions(const Change& change, const Tell& tell) {
    auto [page, from] =
        NextRead(pages.begin(), std::numeric_limits<std::int64_t>::min());
    while (page != pages.end()) {
      const std::optional<std::int64_t> moved = change.FirstMovedIn(
          PositionRun{.first = from, .count = PastRead() - from});
      if (!moved.has_value()) {
        return;
      }
      // A moved position lies before the last page's last read position, so
      // some page holds it or lies past it.
      const std::int64_t moved_page = PageOf(*moved);
      if (page->first != moved_page) {
        page = pages.lower_bound(moved_page);
      }
      const std::size_t index = IndexInPage(*moved);
      if (page->first == moved_page &&
          (page->second.read & (1U << index)) != 0U) {
        const PartWaits waits = AtIndex(page->second, index);
        if (!waits.Empty()) {
          tell(waits, *moved, change);
        }
      }
      std::tie(page, from) = NextRead(page, *moved + 1);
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
    // The last moved position found: a run reaching back to it holds it, so
    // was told at its piece.
    std::optional<std::int64_t> last_moved;
    const std::int64_t end = pieces.rbegin()->first;
    for (std::int64_t from = pieces.begin()->first; from < end;) {
      const std::optional<std::int64_t> moved =
          change.FirstMovedIn(PositionRun{.first = from, .count = end - from});
      if (!moved.has_value()) {
        return;
      }
      const auto piece = std::prev(pieces.upper_bound(*moved));
      for (Entry* const entry : piece->second) {
        if (!last_moved.has_value() || *last_moved < entry->first.first) {
          tell(entry->second.Waits(), entry->first.first, change);
        }
      }
      last_moved = moved;
      from = std::next(piece)->first;
    }
  }
};

namespace {

// The one element or member `step` reaches, as a change names positions.
auto Only(std::uint32_t step) -> PositionRun {
  return {.first = step, .count = 1};
}

}  // namespace

Observable::ObserverRecord::ObserverRecord() = default;
Observable::ObserverRecord::~ObserverRecord() = default;

Observable::Observers::Observers() : word_{} {
  std::construct_at(std::bit_cast<ReachedAloneList*>(&word_));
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
  std::construct_at(std::bit_cast<ReachedAloneList*>(&word_));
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
  PlaceEach(observers_.OnlyReachedAlone());
}

// The updates are enrolled ahead of every reaction, so the walk queues them
// first, each ahead of what the queue holds, and what is left once it meets a
// reaction is reactions, pushed onto the queue's back one after another.
void Observable::PlaceEach(IntrusiveHList<WaitMembership>& enrolled) {
  RuntimeEffects& effects = current_runtime();
  WaitMembership* const first_reaction =
      enrolled.ForEachWhile([&](WaitMembership& membership) {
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
  if (first_reaction == nullptr) {
    return;
  }
  // Only what being reached alone places in a queue of design code is enrolled
  // here, so each is placed in that one.
  IntrusiveList<Schedulable>::BackInserter woken =
      effects.WokenQueueIn(kRegionsOfReachedAlone).PlaceInOrder();
  enrolled.ForEachFrom(*first_reaction, [&](WaitMembership& membership) {
    Reaction& reaction = *membership.observer.GetIf<Reaction>();
    const bool was_woken = reaction.ReachedAlone(woken);
    if constexpr (kKeepsStatistics) {
      KeptWork& kept = TheKeptWork();
      ++kept.counts.memberships_reached;
      if (was_woken) {
        ++kept.counts.executions_woken;
        ++kept.WorkOf(reaction.Context().procedure).woken;
      }
    }
  });
}

auto Observable::EnrolledAt(const VariablePart& part, support::EventEdge edge)
    -> IntrusiveHList<WaitMembership>& {
  Node* node = &observers_.EnsureRecord().root;
  for (const std::uint32_t step : part.path.Steps()) {
    if (node->children == nullptr) {
      node->children = std::make_unique<Children>();
    }
    node = &node->children->by_step[step];
  }
  if (!part.run.has_value()) {
    return node->whole.For(edge);
  }
  if (node->runs == nullptr) {
    node->runs = std::make_unique<Runs>();
  }
  return node->runs->WaitsOn(*part.run, edge);
}

// Tells the waits at `node` of `change`, what happened to its part: the waits
// on all of it, where there are any and the change reached anything, and the
// waits on each run holding a position it may have changed. `tell` tells the
// memberships of one part, handed the position of the part's least significant
// bit.
template <class Tell>
void Observable::TellNode(Node& node, const Change& change, const Tell& tell) {
  if (!node.whole.Empty() && !change.ReachesNothing()) {
    tell(node.whole.Waits(), std::int64_t{0}, change);
  }
  if (node.runs != nullptr) {
    node.runs->TellMoved(change, tell);
  }
}

// Tells the waits reached alone, where there are any and the change reached
// anything, and then those of the tree on the part at `at`, on each part
// holding it, and on each part inside it, `change` being what happened to the
// part. Each part holding it is told which of its elements or members that was,
// and each part inside it what the change says became of that part, a part it
// shows unchanged and everything inside that part passed over. `tell` tells the
// list of what is reached alone, which asks nothing of the change, and the
// memberships of one part what can be said of what moved there.
template <class Tell>
void Observable::TellAround(
    const PartPath& at, const Change& change, const Tell& tell) {
  const auto steps = at.Steps();
  if (IntrusiveHList<WaitMembership>& alone = observers_.ReachedAlone();
      !alone.Empty() && (!steps.empty() || !change.ReachesNothing())) {
    tell(alone);
  }
  if (!observers_.InARecord()) {
    return;
  }
  Node* node = &observers_.Record().root;
  for (const std::uint32_t step : steps) {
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
  if (!observers_.InARecord()) {
    return false;
  }
  const Node* node = &observers_.Record().root;
  for (const std::uint32_t step : at.Steps()) {
    if (node->children == nullptr) {
      return false;
    }
    const auto child = node->children->by_step.find(step);
    if (child == node->children->by_step.end()) {
      return false;
    }
    node = &child->second;
  }
  return node->children != nullptr || node->runs != nullptr ||
         node->whole.WaitsForAnEdge();
}

void Observable::TellChange(
    RuntimeEffects& effects, const PartPath& written, const Change& change,
    bool accumulated) {
  const auto tell = Overloaded{
      [](IntrusiveHList<WaitMembership>& alone) { PlaceEach(alone); },
      [&](const PartWaits& enrolled, std::int64_t lowest, const Change& there) {
        effects.TellChange(enrolled, lowest, there, accumulated);
      }};
  // A path that ends inexactly says only that the write landed somewhere
  // inside the part it names.
  if (written.IsInexact()) {
    TellAround(written, Change::Whole(), tell);
    return;
  }
  TellAround(written, change, tell);
}

auto Observable::EveryWaitReadsTheWhole() const noexcept -> bool {
  const ObserverRecord& record = observers_.Record();
  const Node& root = record.root;
  return root.children == nullptr && root.runs == nullptr &&
         !root.whole.WaitsForAnEdge() && record.accumulator == nullptr;
}

void Observable::WakeEveryWait(RuntimeEffects& effects) {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.changes_told;
  }
  ObserverRecord& record = observers_.Record();
  if (!record.reached_alone.Empty()) {
    PlaceEach(record.reached_alone);
  }
  if (!record.root.whole.Empty()) {
    effects.WakeEach(record.root.whole.For(support::EventEdge::kAnyChange));
  }
}

void Observable::TellIntervalChange(
    RuntimeEffects& effects, const PartPath& at, const Change& change) {
  TellAround(
      at, change,
      Overloaded{
          // Each write of the interval told these as it landed.
          [](IntrusiveHList<WaitMembership>&) {},
          [&](const PartWaits& enrolled, std::int64_t lowest,
              const Change& there) {
            effects.TellIntervalChange(enrolled, lowest, there);
          }});
}

void Observable::Enrol(const VariablePart& part, WaitMembership& membership) {
  const std::optional<QueuedByReaching> queued = membership.WokenByReaching();
  // The names a change gives are given before what else it wakes runs, so an
  // update is told ahead of every wait it shares a list with. So are the
  // processes that wait together for an edge, which only read storage and
  // schedule updates: they then read it as it was before any process of that
  // list writes it, where LRM 4.7 allows either.
  const auto told_first = Overloaded{
      [](const Reaction*) { return false; }, [](const Fanout*) { return true; },
      [](const ClockedEdge*) { return true; }};
  const bool goes_first = queued.has_value() && std::visit(told_first, *queued);
  // An update is of the design's own drives, so it runs where design code does.
  const auto listed_alone = Overloaded{
      [](const Reaction* reaction) {
        return reaction->Regions() == kRegionsOfReachedAlone;
      },
      [](const Fanout* fanout) {
        return fanout->Context().regions == kRegionsOfReachedAlone;
      },
      // What is reached alone is updates and then reactions, and it is neither.
      [](const ClockedEdge*) { return false; }};
  const bool reached_alone =
      queued.has_value() && part.path.IsWhole() && !part.run.has_value() &&
      !support::IsAnEdge(membership.edge) && !ToldPerInterval(membership) &&
      std::visit(listed_alone, *queued);
  // Nothing walks what is reached alone while a wait enrols, since walking it
  // runs nothing that could enrol one, so it may move into a record here.
  IntrusiveHList<WaitMembership>& waits =
      reached_alone ? observers_.ReachedAlone()
                    : EnrolledAt(part, membership.edge);
  if (ToldPerInterval(membership)) {
    ObserverRecord& record = observers_.EnsureRecord();
    if (record.accumulator == nullptr) {
      record.accumulator = std::make_unique<IntervalAccumulator>();
      record.accumulator->place = this;
    }
  }
  if (goes_first) {
    waits.PushFront(membership);
  } else {
    waits.PushBack(membership);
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
  RuntimeEffects& effects = current_runtime();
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
  StopShowingPreponed()->BeforeModify(at, current_runtime().Now());
}

auto Observable::BeforeModifyBits(
    const PartPath& at, value::IntegralView live, value::BitPositions bits)
    -> bool {
  if (!KeepsOriginals()) {
    return false;
  }
  RuntimeEffects& effects = current_runtime();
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
  record.preponed =
      std::make_unique<PreponedSnapshot>(type, live, std::nullopt);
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
  record.preponed =
      std::make_unique<PreponedSnapshot>(type, live, current_runtime().Now());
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
  if (!current_runtime().RegionsHaveBegun()) {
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
  const SimTime now = current_runtime().Now();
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
    const auto every_edge = [](support::EventEdge) { return true; };
    node.whole.Waits().ForEach(
        every_edge, visit_at(VariablePart{.path = path, .run = std::nullopt}));
    if (node.runs != nullptr) {
      node.runs->ForEachPosition(
          [&](std::int64_t position, const PartWaits& waits) {
            waits.ForEach(
                every_edge,
                visit_at(
                    VariablePart{
                        .path = path,
                        .run = PositionRun{.first = position, .count = 1}}));
          });
      for (auto& [run, waits] : node.runs->by_run) {
        waits.Waits().ForEach(
            every_edge, visit_at(VariablePart{.path = path, .run = run}));
      }
    }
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
  const Change change = written.run.has_value() && !written.path.IsInexact()
                            ? Change::Elements(written.run)
                            : Change::Whole();
  const auto visit_list = [&](IntrusiveHList<WaitMembership>& waits) {
    visit(&waits);
  };
  TellAround(
      written.path, change,
      Overloaded{
          visit_list,
          [&](const PartWaits& enrolled, std::int64_t, const Change&) {
            enrolled.ForEachList(visit_list);
          }});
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
    node.whole.Waits().ForEachList(visit_list);
    if (node.runs != nullptr) {
      node.runs->ForEachPosition([&](std::int64_t, const PartWaits& waits) {
        waits.ForEachList(visit_list);
      });
      for (auto& [run, waits] : node.runs->by_run) {
        waits.Waits().ForEachList(visit_list);
      }
    }
    if (node.children != nullptr) {
      for (auto& [step, inside] : node.children->by_step) {
        self(self, inside);
      }
    }
  };
  visit_node(visit_node, observers_.Record().root);
}

}  // namespace lyra::runtime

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
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/part_waits.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/scope_exit.hpp"
#include "lyra/runtime/source_follower.hpp"
#include "lyra/runtime/time_slot.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/value/integral_words.hpp"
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

// What the next wait to enrol is enrolled as. A run is the thread running it,
// and each count this hands out is above the ones it handed out before, until
// it wraps.
auto NextEnrolment() -> std::uint32_t {
  thread_local std::uint32_t enrolled = 0;
  return ++enrolled;
}

}  // namespace

RareWriteState::RareWriteState() = default;
RareWriteState::~RareWriteState() = default;

Observable::Observable() = default;
Observable::~Observable() = default;

auto Observable::TheExtension() -> Extension& {
  if (extension_ == nullptr) {
    extension_ = std::make_unique<Extension>();
  }
  return *extension_;
}

void Observable::InstallRare(std::unique_ptr<RareWriteState> rare) {
  TheExtension().rare = std::move(rare);
}

void Observable::WakeReachedAlone() {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.changes_told;
  }
  // Only a membership through which being reached alone places something of
  // design code in a queue is enrolled here, so each is placed in that one.
  IntrusiveList<Schedulable>::BackInserter woken =
      current_runtime().WokenQueueIn(kRegionsOfReachedAlone).PlaceInOrder();
  reached_alone_.ForEach([&](WaitMembership& membership) {
    QueuedByReaching queued = *membership.WokenByReaching();
    const bool was_woken = queued.ReachedAlone(woken);
    if constexpr (kKeepsStatistics) {
      KeptWork& kept = TheKeptWork();
      ++kept.counts.memberships_reached;
      if (was_woken) {
        ++kept.counts.executions_woken;
        ++kept.WorkOf(queued.Context().procedure).woken;
      }
    }
  });
}

auto Observable::EnrolledAt(const VariablePart& part, support::EventEdge edge)
    -> IntrusiveHList<WaitMembership>& {
  Node* node = &TheExtension().root;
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

// Tells the waits on the part at `at`, on each part holding it, and on each
// part inside it, `change` being what happened to the part. Each part holding
// it is told which of its elements or members that was, and each part inside
// it what the change says became of that part, a part it shows unchanged and
// everything inside that part passed over. `tell` tells the memberships of one
// part what can be said of what moved there, and what is reached alone, which
// reads the whole place, that it changed.
template <class Tell>
void Observable::TellAround(
    const PartPath& at, const Change& change, const Tell& tell) {
  const auto steps = at.Steps();
  if (!steps.empty() || !change.ReachesNothing()) {
    tell(reached_alone_);
  }
  if (extension_ == nullptr) {
    return;
  }
  Node* node = &extension_->root;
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
  if (extension_ == nullptr) {
    return false;
  }
  const Node* node = &extension_->root;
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
      [&](IntrusiveHList<WaitMembership>& enrolled) {
        effects.TellChange(enrolled, accumulated);
      },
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

auto Observable::WaitsAllReadingTheWhole() noexcept
    -> IntrusiveHList<WaitMembership>* {
  Extension& extension = *extension_;
  Node& root = extension.root;
  if (root.children != nullptr || root.runs != nullptr ||
      root.whole.WaitsForAnEdge() || KeepsOriginals()) {
    return nullptr;
  }
  IntrusiveHList<WaitMembership>& enrolled =
      root.whole.For(support::EventEdge::kAnyChange);
  return enrolled.Empty() ? &reached_alone_ : &enrolled;
}

void Observable::TellIntervalChange(
    RuntimeEffects& effects, const PartPath& at, const Change& change) {
  TellAround(
      at, change,
      Overloaded{
          [&](IntrusiveHList<WaitMembership>& enrolled) {
            effects.TellIntervalChange(enrolled);
          },
          [&](const PartWaits& enrolled, std::int64_t lowest,
              const Change& there) {
            effects.TellIntervalChange(enrolled, lowest, there);
          }});
}

void Observable::Enrol(const VariablePart& part, WaitMembership& membership) {
  membership.enrolled_as = NextEnrolment();
  const bool reached_alone =
      membership.woken_by_reaching && part.path.IsWhole() &&
      !part.run.has_value() && !support::IsAnEdge(membership.edge) &&
      !ToldPerInterval(membership) &&
      membership.WokenByReaching()->Regions() == kRegionsOfReachedAlone;
  if (reached_alone && (extension_ == nullptr || !extension_->HoldsWaits())) {
    reached_alone_.PushBack(membership);
    return;
  }
  // Every wait enrolled before this one goes ahead of it. Nothing walks what
  // is reached alone while a wait enrols, since walking it runs nothing that
  // could enrol one.
  Extension& extension = TheExtension();
  extension.root.whole.For(support::EventEdge::kAnyChange)
      .Append(reached_alone_);
  EnrolledAt(part, membership.edge).PushBack(membership);
  if (ToldPerInterval(membership) && extension.accumulator == nullptr) {
    extension.accumulator = std::make_unique<IntervalAccumulator>();
    extension.accumulator->place = this;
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

// The loose originals lying somewhere inside the part at `at`: those whose
// steps the part's steps begin.
auto LooseInside(std::vector<PartOriginalAt>& loose, const PartPath& at) {
  return loose | std::views::filter([&](const PartOriginalAt& entry) {
           return at.IsPrefixOf(entry.at);
         });
}

// Puts back the originals of `parts`, `bits` and `loose`, none lying in
// another of the first two, and the last newest first; `TakeOut` takes them
// out again in the opposite order.
template <class Parts, class Bits, class Loose>
void PutBack(Parts& parts, Bits& bits, Loose& loose) {
  for (const PartOriginalAt& entry : std::views::reverse(loose)) {
    entry.original->Exchange();
  }
  for (const PartOriginalAt& entry : parts) {
    entry.original->Exchange();
  }
  for (BitsOriginalAt& entry : bits) {
    entry.bits.Exchange();
  }
}
template <class Parts, class Bits, class Loose>
void TakeOut(Parts& parts, Bits& bits, Loose& loose) {
  for (BitsOriginalAt& entry : bits) {
    entry.bits.Exchange();
  }
  for (const PartOriginalAt& entry : parts) {
    entry.original->Exchange();
  }
  for (const PartOriginalAt& entry : loose) {
    entry.original->Exchange();
  }
}

// A copy `copy` makes of what the part it copies holds, in bytes `storage`
// hands out, with the originals of `parts`, `bits` and `loose`, all inside
// that part, put back while it is made.
template <class Parts, class Bits, class Loose>
auto CopyWithOriginals(
    Parts& parts, Bits& bits, Loose& loose, CopyOriginal copy,
    EffectStorage& storage) -> OwnedOriginal {
  PutBack(parts, bits, loose);
  const ScopeExit take_out([&] { TakeOut(parts, bits, loose); });
  return copy(storage);
}

// Keeps the original of the part at `at`, an exact path, in `kept`, which
// holds none of a part holding it, in bytes `storage` hands out. The originals
// of the parts and bits inside it are what they held before they were first
// modified, so they are put back while this part is copied and taken out again
// after, and the part's original takes their place. Where `loose` is handed,
// the loose originals inside the part are put back and replaced too, and
// every original replaced goes to `replaced` rather than ending.
void KeepIn(
    KeptOriginals& kept, const PartPath& at, CopyOriginal copy,
    EffectStorage& storage, std::vector<PartOriginalAt>* loose = nullptr,
    std::vector<OwnedOriginal>* replaced = nullptr) {
  const auto parts = Inside(kept.parts, at);
  const auto bits = Inside(kept.bits, at);
  std::vector<PartOriginalAt> no_loose;
  std::vector<PartOriginalAt>& loose_kept =
      loose == nullptr ? no_loose : *loose;
  auto loose_inside = LooseInside(loose_kept, at);
  OwnedOriginal original =
      CopyWithOriginals(parts, bits, loose_inside, copy, storage);
  if (replaced != nullptr) {
    for (PartOriginalAt& entry : parts) {
      replaced->push_back(std::move(entry.original));
    }
    for (PartOriginalAt& entry : loose_inside) {
      replaced->push_back(std::move(entry.original));
    }
  }
  std::erase_if(loose_kept, [&](const PartOriginalAt& entry) {
    return at.IsPrefixOf(entry.at);
  });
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
    KeptOriginals& kept, const PartPath& at, value::IntegralView live,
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

// Drops what `preponed` kept for an earlier time slot than `now`, which then
// keeps nothing until the slot first modifies or reads the place.
void StartSlot(PreponedOriginals& preponed, SimTime now) {
  if (preponed.slot == now) {
    return;
  }
  preponed.slot = now;
  preponed.parts.clear();
  preponed.bits.clear();
  preponed.loose.clear();
  preponed.read.clear();
  preponed.replaced.clear();
}

// Keeps in `preponed` what the part at `at` held in the Preponed region of the
// current slot, where nothing kept there holds it yet: `copy` copies it as it
// stands, which it does until this modification. A part an inexact path
// reaches is kept loose, unless a loose original of the same part is kept.
void KeepPreponedIn(
    PreponedOriginals& preponed, RuntimeEffects& effects, const PartPath& at,
    CopyOriginal copy) {
  StartSlot(preponed, effects.Now());
  if (Holds(preponed.parts, at)) {
    return;
  }
  EffectStorage& storage = effects.StorageForEffects();
  if (!at.IsInexact()) {
    KeepIn(preponed, at, copy, storage, &preponed.loose, &preponed.replaced);
    return;
  }
  OwnedOriginal original = copy(storage);
  const bool kept =
      std::ranges::any_of(preponed.loose, [&](const PartOriginalAt& entry) {
        return entry.original->Live() == original->Live();
      });
  if (!kept) {
    preponed.loose.push_back({.at = at, .original = std::move(original)});
  }
}

}  // namespace

auto Observable::KeepOriginals(const PartPath& at, CopyOriginal copy) -> bool {
  RuntimeEffects& effects = current_runtime();
  if (PreponedOriginals* const preponed = extension_->preponed.get()) {
    KeepPreponedIn(*preponed, effects, at, copy);
  }
  IntervalAccumulator* const accumulator = extension_->accumulator.get();
  if (accumulator == nullptr) {
    return false;
  }
  return AccumulateAt(*accumulator, effects, at, [&] {
    KeepIn(*accumulator, at, copy, effects.StorageForEffects());
  });
}

void Observable::KeepPreponedAt(const PartPath& at, CopyOriginal copy) {
  KeepPreponedIn(*extension_->preponed, current_runtime(), at, copy);
}

auto Observable::BeforeModifyBits(
    const PartPath& at, value::IntegralView live, value::BitPositions bits)
    -> bool {
  if (!KeepsOriginals()) {
    return false;
  }
  RuntimeEffects& effects = current_runtime();
  if (PreponedOriginals* const preponed = extension_->preponed.get()) {
    StartSlot(*preponed, effects.Now());
    if (!Holds(preponed->parts, at)) {
      KeepBitsIn(*preponed, at, live, bits);
    }
  }
  IntervalAccumulator* const accumulator = extension_->accumulator.get();
  if (accumulator == nullptr) {
    return false;
  }
  return AccumulateAt(*accumulator, effects, at, [&] {
    KeepBitsIn(*accumulator, at, live, bits);
  });
}

void Observable::ArmSampling() {
  Extension& extension = TheExtension();
  if (extension.preponed != nullptr) {
    return;
  }
  extension.preponed = std::make_unique<PreponedOriginals>();
  extension.preponed->slot = current_runtime().Now();
}

void Observable::ArmSamplingAt(const PartPath& at, CopyOriginal make_default) {
  ArmSampling();
  PreponedOriginals& preponed = *extension_->preponed;
  RuntimeEffects& effects = current_runtime();
  StartSlot(preponed, effects.Now());
  if (Holds(preponed.parts, at)) {
    return;
  }
  KeepIn(
      preponed, at, make_default, effects.StorageForEffects(), &preponed.loose,
      &preponed.replaced);
}

auto Observable::ArmedPreponed() -> PreponedOriginals& {
  PreponedOriginals* const preponed =
      extension_ == nullptr ? nullptr : extension_->preponed.get();
  if (preponed == nullptr) {
    throw InternalError(
        "Observable: a sampled value was asked of a place nothing armed to "
        "answer for one -- please report this as a bug");
  }
  StartSlot(*preponed, current_runtime().Now());
  return *preponed;
}

namespace {

// Where what the part at `at`, which lies at `live`, held in the Preponed
// region of the current slot lies, where a part holding it, or the part
// itself, was kept: within that original, where the part lies within the part
// kept. None where no such part was kept.
auto HeldWithin(
    const PreponedOriginals& preponed, const PartPath& at, const void* live)
    -> const void* {
  const auto at_or_before = std::ranges::upper_bound(
      preponed.parts, at, ByStep{}, &PartOriginalAt::at);
  if (at_or_before == preponed.parts.begin() ||
      !std::prev(at_or_before)->at.IsPrefixOf(at)) {
    return nullptr;
  }
  const PartOriginal& holding = *std::prev(at_or_before)->original;
  const std::optional<std::size_t> offset =
      value::OffsetWithin(holding.Live(), holding.Size(), live);
  if (!offset.has_value()) {
    throw SimulationError::LimitOfTheTool(
        "a sampled value of an element of an array, read through a reference, "
        "in the time slot the array was written whole is not yet supported");
  }
  return value::Offset(holding.Kept(), *offset);
}

}  // namespace

auto Observable::PreponedAt(
    const PartPath& at, const void* live, CopyOriginal copy) -> const void* {
  // The answer at time zero is the default sampled value (LRM 16.5.1). Arming
  // keeps it where it is not what the place holds, as a net's, which is its
  // type's, and which a read reaching the net arms it to keep. An initializer
  // may read a variable before the design arms it, and then no time slot has
  // begun, so no Preponed region either, and the default is what its
  // declaration assigns, which the cell holds once that declaration has run,
  // as any other read during initialization finds it (LRM 10.5).
  if (!Sampled() && !current_runtime().RegionsHaveBegun()) {
    return live;
  }
  PreponedOriginals& preponed = ArmedPreponed();
  if (const void* const held = HeldWithin(preponed, at, live)) {
    return held;
  }
  // Originals inside the part were kept: the part as it held them is copied
  // once, with them put back, and every read of it in the slot finds that.
  const auto parts = Inside(preponed.parts, at);
  const auto bits = Inside(preponed.bits, at);
  auto loose = LooseInside(preponed.loose, at);
  if (parts.empty() && bits.empty() && std::ranges::empty(loose)) {
    return live;
  }
  const auto read =
      std::ranges::find_if(preponed.read, [&](const PartOriginalAt& entry) {
        return entry.at == at && entry.original->Live() == live;
      });
  if (read != preponed.read.end()) {
    return read->original->Kept();
  }
  OwnedOriginal copied = CopyWithOriginals(
      parts, bits, loose, copy, current_runtime().StorageForEffects());
  const void* const kept = copied->Kept();
  preponed.read.push_back({.at = at, .original = std::move(copied)});
  return kept;
}

auto Observable::EveryEnrolled() -> std::vector<Enrolled> {
  std::vector<Enrolled> enrolled;
  const auto collect_one = [&](const VariablePart& part) {
    return [&enrolled, part](WaitMembership& membership) {
      enrolled.push_back({.part = part, .membership = &membership});
    };
  };
  const auto collect = [&](const PartPath& path, Node& node) {
    const auto every_edge = [](support::EventEdge) { return true; };
    node.whole.Waits().ForEach(
        every_edge,
        collect_one(VariablePart{.path = path, .run = std::nullopt}));
    if (node.runs != nullptr) {
      node.runs->ForEachPosition(
          [&](std::int64_t position, const PartWaits& waits) {
            waits.ForEach(
                every_edge,
                collect_one(
                    VariablePart{
                        .path = path,
                        .run = PositionRun{.first = position, .count = 1}}));
          });
      for (auto& [run, waits] : node.runs->by_run) {
        waits.Waits().ForEach(
            every_edge, collect_one(VariablePart{.path = path, .run = run}));
      }
    }
  };
  const auto collect_under = [&](const auto& self, const PartPath& parent,
                                 Children* children) -> void {
    if (children == nullptr) {
      return;
    }
    for (auto& [step, node] : children->by_step) {
      const PartPath path = parent.Join(PartPath::Child(step));
      collect(path, node);
      self(self, path, node.children.get());
    }
  };
  const PartPath whole{};
  reached_alone_.ForEach(
      collect_one(VariablePart{.path = whole, .run = std::nullopt}));
  if (extension_ != nullptr) {
    collect(whole, extension_->root);
    collect_under(collect_under, whole, extension_->root.children.get());
  }
  return enrolled;
}

void Observable::ForEachWaitListReachedBy(
    const VariablePart& written, base::FunctionRef<void(WaitsReached)> visit) {
  if (written.path.IsWhole() && !written.run.has_value()) {
    visit(WholePlace{.place = this});
    return;
  }
  const Change change = written.run.has_value() && !written.path.IsInexact()
                            ? Change::Elements(written.run)
                            : Change::Whole();
  TellAround(
      written.path, change,
      Overloaded{
          [&](IntrusiveHList<WaitMembership>& enrolled) {
            if (!enrolled.Empty()) {
              visit(&enrolled);
            }
          },
          [&](const PartWaits& enrolled, std::int64_t, const Change&) {
            enrolled.ForEachList(
                [&](IntrusiveHList<WaitMembership>& waits) { visit(&waits); });
          }});
}

void Observable::ForEachWaitList(base::FunctionRef<void(WaitsReached)> visit) {
  if (!reached_alone_.Empty()) {
    visit(&reached_alone_);
  }
  if (extension_ == nullptr) {
    return;
  }
  const auto visit_list = [&](IntrusiveHList<WaitMembership>& waits) {
    visit(&waits);
  };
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
  visit_node(visit_node, extension_->root);
}

}  // namespace lyra::runtime

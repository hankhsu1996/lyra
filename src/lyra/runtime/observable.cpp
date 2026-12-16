#include "lyra/runtime/observable.hpp"

#include <algorithm>
#include <cstdint>
#include <iterator>
#include <map>
#include <memory>
#include <optional>
#include <ranges>
#include <utility>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/part_waits.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/scope_exit.hpp"
#include "lyra/runtime/time_slot.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/value/integral_words.hpp"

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
// The runs holding a position a change moved are found as a split interval map
// finds them: the positions are cut into pieces at both ends of every run, each
// piece listing the runs covering it, and from each moved position the walk
// goes to its piece, tells the runs there, and goes on from the piece's end. A
// run read for the first time splits only the pieces holding its two ends and
// joins the lists of the pieces it covers. What a change costs so follows the
// pieces holding a moved position and the runs over them, and what a run costs
// to add, the pieces it covers.
struct Observable::Runs {
  using Entry = std::map<PositionRun, PartWaits>::value_type;
  using Pieces = std::map<std::int64_t, std::vector<Entry*>>;

  std::map<PositionRun, PartWaits> by_run;
  // Each piece, by where it begins, reaching to where the next one begins. The
  // last begins where the last run ends, and no run covers it.
  Pieces pieces;

  [[nodiscard]] auto WaitsOn(PositionRun run) -> PartWaits& {
    const auto [entry, made] = by_run.try_emplace(run);
    if (made && run.count > 0) {
      const auto past = PieceBeginningAt(EndOf(run));
      for (auto piece = PieceBeginningAt(run.first); piece != past; ++piece) {
        piece->second.push_back(&*entry);
      }
    }
    return entry->second;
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

  // Has `tell` tell each run holding a position `change` may have changed,
  // once, with the run's first position: its least significant bit, where its
  // positions are bits. Never folded into telling a node, which every write a
  // wait watches goes through and most with no run to walk; the walk's
  // registers would otherwise be saved on each.
  template <class Tell>
  [[gnu::noinline]] void TellMoved(const Change& change, const Tell& tell) {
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
          tell(entry->second, entry->first.first, change);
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
// and every count this hands out is above every one it handed out before.
auto NextEnrolment() -> std::uint64_t {
  thread_local std::uint64_t enrolled = 0;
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
  IntrusiveList<Schedulable>::BackInserter woken =
      reached_alone_.Front().woken_by_reaching->WokenInto().PlaceInOrder();
  reached_alone_.ForEach([&](WaitMembership& membership) {
    const bool was_woken = membership.woken_by_reaching->ReachedAlone(woken);
    if constexpr (kKeepsStatistics) {
      KeptWork& kept = TheKeptWork();
      ++kept.counts.memberships_reached;
      if (was_woken) {
        ++kept.counts.executions_woken;
        ++kept.WorkOf(membership.woken_by_reaching->Context().procedure).woken;
      }
    }
  });
}

auto Observable::EnrolledAt(const VariablePart& part) -> PartWaits& {
  Node* node = &TheExtension().root;
  for (const std::uint32_t step : part.path.Steps()) {
    if (node->children == nullptr) {
      node->children = std::make_unique<Children>();
    }
    node = &node->children->by_step[step];
  }
  if (!part.run.has_value()) {
    return node->whole;
  }
  if (node->runs == nullptr) {
    node->runs = std::make_unique<Runs>();
  }
  return node->runs->WaitsOn(*part.run);
}

// Tells the waits at `node` of `change`, what happened to its part: the waits
// on all of it, where there are any and the change reached anything, and the
// waits on each run holding a position it may have changed. `tell` tells the
// memberships of one part, handed the position of the part's least significant
// bit.
template <class Tell>
void Observable::TellNode(Node& node, const Change& change, const Tell& tell) {
  if (!node.whole.Empty() && !change.ReachesNothing()) {
    tell(node.whole, std::int64_t{0}, change);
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
// part what can be said of what moved there, and the reactions reached alone,
// which read the whole place, that it changed.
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
      [&](IntrusiveList<WaitMembership>& enrolled) {
        effects.TellChange(enrolled, accumulated);
      },
      [&](PartWaits& enrolled, std::int64_t lowest, const Change& there) {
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
    -> IntrusiveList<WaitMembership>* {
  Extension& extension = *extension_;
  Node& root = extension.root;
  if (root.children != nullptr || root.runs != nullptr ||
      root.whole.WaitsForAnEdge() || extension.accumulator != nullptr) {
    return nullptr;
  }
  IntrusiveList<WaitMembership>& enrolled = root.whole.ForAnyChange();
  return enrolled.Empty() ? &reached_alone_ : &enrolled;
}

void Observable::TellIntervalChange(
    RuntimeEffects& effects, const PartPath& at, const Change& change) {
  TellAround(
      at, change,
      Overloaded{
          [&](IntrusiveList<WaitMembership>& enrolled) {
            effects.TellIntervalChange(enrolled);
          },
          [&](PartWaits& enrolled, std::int64_t lowest, const Change& there) {
            effects.TellIntervalChange(enrolled, lowest, there);
          }});
}

void Observable::Enrol(const VariablePart& part, WaitMembership& membership) {
  membership.enrolled_as = NextEnrolment();
  const bool reached_alone =
      membership.woken_by_reaching != nullptr && part.path.IsWhole() &&
      !part.run.has_value() && !support::IsAnEdge(membership.edge) &&
      !ToldPerInterval(membership) &&
      (reached_alone_.Empty() ||
       &reached_alone_.Front().woken_by_reaching->WokenInto() ==
           &membership.woken_by_reaching->WokenInto());
  if (reached_alone && (extension_ == nullptr || !extension_->HoldsWaits())) {
    reached_alone_.PushBack(membership);
    return;
  }
  // Every wait enrolled before this one goes ahead of it. Nothing walks the
  // reactions reached alone while a wait enrols, since walking them runs
  // nothing that could enrol one.
  Extension& extension = TheExtension();
  extension.root.whole.ForAnyChange().Append(reached_alone_);
  EnrolledAt(part).PushBack(membership);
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

// Keeps the original of the part at `at` in `accumulator`, which holds none of
// a part holding it, in bytes `storage` hands out. The originals of the parts
// and bits inside it are what they held before the interval first modified
// them, so they are put back while this part is copied and taken out again
// after.
void KeepIn(
    IntervalAccumulator& accumulator, const PartPath& at, CopyOriginal copy,
    EffectStorage& storage) {
  const auto parts = Inside(accumulator.parts, at);
  const auto bits = Inside(accumulator.bits, at);
  const auto exchange = [&] {
    for (const PartOriginalAt& entry : parts) {
      entry.original->Exchange();
    }
    for (BitsOriginalAt& entry : bits) {
      entry.bits.Exchange();
    }
  };
  exchange();
  OwnedOriginal original = [&] {
    const ScopeExit put_back(exchange);
    return copy(storage);
  }();
  accumulator.bits.erase(bits.begin(), bits.end());
  accumulator.parts.insert(
      accumulator.parts.erase(parts.begin(), parts.end()),
      PartOriginalAt{.at = at, .original = std::move(original)});
}

}  // namespace

namespace {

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

auto Observable::Accumulate(const PartPath& at, CopyOriginal copy) -> bool {
  RuntimeEffects& effects = current_runtime();
  IntervalAccumulator& accumulator = *extension_->accumulator;
  return AccumulateAt(accumulator, effects, at, [&] {
    KeepIn(accumulator, at, copy, effects.StorageForEffects());
  });
}

auto Observable::BeforeModifyBits(
    const PartPath& at, value::IntegralView live, value::BitPositions bits)
    -> bool {
  if (!WatchedPerInterval()) {
    return false;
  }
  IntervalAccumulator& accumulator = *extension_->accumulator;
  return AccumulateAt(accumulator, current_runtime(), at, [&] {
    auto kept = std::ranges::lower_bound(
        accumulator.bits, at, ByStep{}, &BitsOriginalAt::at);
    if (kept == accumulator.bits.end() || kept->at != at) {
      kept = accumulator.bits.insert(
          kept, BitsOriginalAt{.at = at, .bits = BitsOriginal(live)});
    }
    kept->bits.Keep(bits);
  });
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
    node.whole.ForEach(
        every_edge,
        collect_one(VariablePart{.path = path, .run = std::nullopt}));
    if (node.runs != nullptr) {
      for (auto& [run, waits] : node.runs->by_run) {
        waits.ForEach(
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
          [&](IntrusiveList<WaitMembership>& enrolled) {
            if (!enrolled.Empty()) {
              visit(&enrolled);
            }
          },
          [&](PartWaits& enrolled, std::int64_t, const Change&) {
            enrolled.ForEachList(
                [&](IntrusiveList<WaitMembership>& waits) { visit(&waits); });
          }});
}

void Observable::ForEachWaitList(base::FunctionRef<void(WaitsReached)> visit) {
  if (!reached_alone_.Empty()) {
    visit(&reached_alone_);
  }
  if (extension_ == nullptr) {
    return;
  }
  const auto visit_list = [&](IntrusiveList<WaitMembership>& waits) {
    visit(&waits);
  };
  const auto visit_node = [&](const auto& self, Node& node) -> void {
    node.whole.ForEachList(visit_list);
    if (node.runs != nullptr) {
      for (auto& [run, waits] : node.runs->by_run) {
        waits.ForEachList(visit_list);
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

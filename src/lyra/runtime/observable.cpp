#include "lyra/runtime/observable.hpp"

#include <algorithm>
#include <cstdint>
#include <iterator>
#include <map>
#include <memory>
#include <optional>
#include <ranges>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/scope_exit.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/value_change_wait.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

// The nodes one step below a part, by the step that reaches each. A node stays
// where it is made, since the waits enrolled at it point into it.
struct Observable::Children {
  std::map<std::uint32_t, Node> by_step;
};

namespace {

// The one element or member `step` reaches, as a change names positions.
auto Only(std::uint32_t step) -> PositionRun {
  return {.first = step, .count = 1};
}

}  // namespace

Observable::Observable() = default;
Observable::~Observable() = default;

auto Observable::EnrolledAt(const PartPath& path, bool reads_positions)
    -> IntrusiveList<WaitMembership>& {
  Node* node = &root_;
  for (const std::uint32_t step : path.Steps()) {
    if (node->children == nullptr) {
      node->children = std::make_unique<Children>();
    }
    node = &node->children->by_step[step];
  }
  node->positions_read = node->positions_read || reads_positions;
  return node->enrolled;
}

// Tells the waits on the part at `at`, on each part holding it, and on each
// part inside it, `change` being what happened to the part. Each part holding
// it is told which of its elements or members that was, and each part inside
// it what the change says became of that part, a part it shows unchanged and
// everything inside that part passed over. `tell` tells the memberships of one
// part what can be said of what moved there.
template <class Tell>
void Observable::TellAround(
    const PartPath& at, const Change& change, Tell tell) {
  Node* node = &root_;
  for (const std::uint32_t step : at.Steps()) {
    tell(node->enrolled, Change::Elements(Only(step)));
    if (node->children == nullptr) {
      return;
    }
    const auto child = node->children->by_step.find(step);
    if (child == node->children->by_step.end()) {
      return;
    }
    node = &child->second;
  }
  tell(node->enrolled, change);
  if (node->children != nullptr) {
    TellInside(*node, change, tell);
  }
}

// Tells the waits on each part inside `holding`, which a part watched below
// it makes, `change` being what happened to `holding`.
template <class Tell>
void Observable::TellInside(Node& holding, const Change& change, Tell tell) {
  for (auto& [step, inside] : holding.children->by_step) {
    if (const std::optional<Change> deeper = change.Inside(step)) {
      tell(inside.enrolled, *deeper);
      if (inside.children != nullptr) {
        TellInside(inside, *deeper, tell);
      }
    }
  }
}

auto Observable::WatchedInside(const PartPath& at) const -> bool {
  const Node* node = &root_;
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
  return node->children != nullptr || node->positions_read;
}

void Observable::TellChange(
    RuntimeEffects& effects, const PartPath& written, const Change& change,
    bool accumulated) {
  const auto tell = [&](IntrusiveList<WaitMembership>& enrolled,
                        const Change& there) {
    effects.TellChange(enrolled, there, accumulated);
  };
  // A path that ends inexactly says only that the write landed somewhere
  // inside the part it names.
  if (written.IsInexact()) {
    TellAround(written, Change::Whole(), tell);
    return;
  }
  TellAround(written, change, tell);
}

void Observable::TellIntervalChange(
    RuntimeEffects& effects, const PartPath& at, const Change& change) {
  TellAround(
      at, change,
      [&](IntrusiveList<WaitMembership>& enrolled, const Change& there) {
        effects.TellIntervalChange(enrolled, there);
      });
}

void Observable::Enrol(const PartPath& path, WaitMembership& membership) {
  EnrolledAt(path, membership.reads.has_value()).PushBack(membership);
  if (std::holds_alternative<PerIntervalAwaiter*>(membership.observer) &&
      accumulator_ == nullptr) {
    accumulator_ = std::make_unique<IntervalAccumulator>();
    accumulator_->place = this;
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
  IntervalAccumulator& accumulator = *accumulator_;
  return AccumulateAt(accumulator, effects, at, [&] {
    KeepIn(accumulator, at, copy, effects.StorageForEffects());
  });
}

auto Observable::BeforeModifyBits(
    const PartPath& at, value::IntegralView live, value::BitPositions bits)
    -> bool {
  if (accumulator_ == nullptr) {
    return false;
  }
  IntervalAccumulator& accumulator = *accumulator_;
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
  const auto collect = [&](const PartPath& path,
                           IntrusiveList<WaitMembership>& waits) {
    waits.ForEach([&](WaitMembership& membership) {
      enrolled.push_back({.path = path, .membership = &membership});
    });
  };
  const auto collect_under = [&](const auto& self, const PartPath& parent,
                                 Children* children) -> void {
    if (children == nullptr) {
      return;
    }
    for (auto& [step, node] : children->by_step) {
      const PartPath path = parent.Join(PartPath::Child(step));
      collect(path, node.enrolled);
      self(self, path, node.children.get());
    }
  };
  const PartPath whole;
  collect(whole, root_.enrolled);
  collect_under(collect_under, whole, root_.children.get());
  return enrolled;
}

}  // namespace lyra::runtime

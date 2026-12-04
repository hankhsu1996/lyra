#include "lyra/runtime/event_queue.hpp"

#include <algorithm>
#include <bit>
#include <cstdint>
#include <optional>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/time_slot.hpp"

namespace lyra::runtime {

namespace {

auto BitIsSet(SimTime time, std::uint8_t bit) -> bool {
  return ((time >> bit) & 1U) != 0;
}

// Kept apart from the one call that can reach it, which every time step asks,
// so that the call pays nothing for building the error it never raises.
[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void TimeMovedOnFromWork() {
  throw InternalError(
      "EventQueue::MoveToEarliest: time moved on with events left in the "
      "current slot -- please report this as a bug");
}

}  // namespace

EventQueue::EventQueue(EffectStorage& storage)
    : storage_(&storage), current_(storage) {
}

auto EventQueue::Later(SimTime when) -> TimeSlot& {
  if (earliest_ != nullptr) {
    if (when == earliest_->at) {
      return earliest_->slot;
    }
    if (when < earliest_->at) {
      Hang(*earliest_, Reach(root_, earliest_->at));
      return HoldAsEarliest(when);
    }
  } else if (const Leaf* const first = Leftmost(root_);
             first == nullptr || when < first->at) {
    return HoldAsEarliest(when);
  }
  Leaf* const reached = Reach(root_, when);
  if (reached != nullptr && reached->at == when) {
    return reached->slot;
  }
  Leaf& leaf = TakeLeaf();
  leaf.at = when;
  ++later_held_;
  Hang(leaf, reached);
  return leaf.slot;
}

auto EventQueue::HoldAsEarliest(SimTime when) -> TimeSlot& {
  Leaf& leaf = TakeLeaf();
  leaf.at = when;
  leaf.parent = nullptr;
  ++later_held_;
  earliest_ = &leaf;
  return leaf.slot;
}

void EventQueue::Hang(Leaf& leaf, Leaf* reached) {
  if (reached == nullptr) {
    leaf.parent = nullptr;
    root_ = Child{.branch = nullptr, .leaf = &leaf};
    return;
  }
  // Every time in a subtree shares the bits above its branch's, so the new
  // branch goes where the path first reaches a branch splitting on a lower
  // bit than the one this time first differs from the one reached in, or a
  // leaf.
  const SimTime when = leaf.at;
  const auto bit =
      static_cast<std::uint8_t>(std::bit_width(when ^ reached->at) - 1);
  Branch* parent = nullptr;
  bool on_later_side = false;
  Child* at = &root_;
  while (at->branch != nullptr && at->branch->bit > bit) {
    parent = at->branch;
    on_later_side = BitIsSet(when, parent->bit);
    at = &parent->Side(on_later_side);
  }
  Branch& branch = TakeBranch();
  branch.bit = bit;
  branch.parent = parent;
  branch.on_later_side = on_later_side;
  const bool leaf_later = BitIsSet(when, bit);
  const Child displaced = *at;
  branch.Side(!leaf_later) = displaced;
  Reparent(displaced, &branch, !leaf_later);
  branch.Side(leaf_later) = Child{.branch = nullptr, .leaf = &leaf};
  leaf.parent = &branch;
  leaf.on_later_side = leaf_later;
  *at = Child{.branch = &branch, .leaf = nullptr};
}

// Between two slots nothing is part way through being placed in a later one,
// which is what lets the later slots left empty go here.
auto EventQueue::MoveToEarliest() -> std::optional<SimTime> {
  if (!ForgetIfEmpty(current_)) [[unlikely]] {
    TimeMovedOnFromWork();
  }
  if (later_held_ >= next_look_at_) [[unlikely]] {
    LetGoOfEmptied();
  }
  while (Leaf* const earliest = First()) {
    const bool holds = current_.Append(earliest->slot);
    const SimTime at = earliest->at;
    LetGo(*earliest);
    if (holds) {
      return at;
    }
  }
  return std::nullopt;
}

void EventQueue::LetGoOfEmptied() {
  emptied_.clear();
  for (Leaf* leaf = First(); leaf != nullptr; leaf = After(*leaf)) {
    if (ForgetIfEmpty(leaf->slot)) {
      emptied_.push_back(leaf);
    }
  }
  for (Leaf* const leaf : emptied_) {
    LetGo(*leaf);
  }
  next_look_at_ = std::max(2 * later_held_, kHeldBeforeFirstLook);
}

void EventQueue::LetGo(Leaf& leaf) {
  Branch* const parent = leaf.parent;
  if (&leaf == earliest_) {
    earliest_ = nullptr;
  } else if (parent == nullptr) {
    root_ = Child{};
  } else {
    const Child sibling = parent->Side(!leaf.on_later_side);
    ChildAt(parent->parent, parent->on_later_side) = sibling;
    Reparent(sibling, parent->parent, parent->on_later_side);
    parent->next_spare = spare_branches_;
    spare_branches_ = parent;
  }
  --later_held_;
  leaf.next_spare = spare_leaves_;
  spare_leaves_ = &leaf;
}

auto EventQueue::ChildAt(Branch* parent, bool on_later_side) -> Child& {
  return parent == nullptr ? root_ : parent->Side(on_later_side);
}

auto EventQueue::TakeLeaf() -> Leaf& {
  Leaf* const spare = spare_leaves_;
  if (spare == nullptr) {
    return MakeLeaf();
  }
  spare_leaves_ = spare->next_spare;
  return *spare;
}

auto EventQueue::TakeBranch() -> Branch& {
  Branch* const spare = spare_branches_;
  if (spare == nullptr) {
    return MakeBranch();
  }
  spare_branches_ = spare->next_spare;
  return *spare;
}

auto EventQueue::MakeLeaf() -> Leaf& {
  return leaves_.emplace_back(*storage_);
}

auto EventQueue::MakeBranch() -> Branch& {
  return branches_.emplace_back();
}

auto EventQueue::LaterTimesHolding() const -> std::vector<SimTime> {
  std::vector<SimTime> times;
  for (const Leaf* leaf = First(); leaf != nullptr; leaf = After(*leaf)) {
    if (!leaf->slot.Empty()) {
      times.push_back(leaf->at);
    }
  }
  return times;
}

auto EventQueue::Reach(Child child, SimTime when) -> Leaf* {
  while (child.branch != nullptr) {
    child = child.branch->Side(BitIsSet(when, child.branch->bit));
  }
  return child.leaf;
}

auto EventQueue::Leftmost(Child child) -> Leaf* {
  while (child.branch != nullptr) {
    child = child.branch->earlier;
  }
  return child.leaf;
}

// Up while the subtree just left hangs on the later side, then the leftmost
// leaf of the first later side not yet visited.
auto EventQueue::Next(const Leaf& leaf) -> Leaf* {
  Branch* parent = leaf.parent;
  bool on_later_side = leaf.on_later_side;
  while (parent != nullptr && on_later_side) {
    on_later_side = parent->on_later_side;
    parent = parent->parent;
  }
  return parent == nullptr ? nullptr : Leftmost(parent->later);
}

void EventQueue::Reparent(Child child, Branch* parent, bool on_later_side) {
  if (child.branch != nullptr) {
    child.branch->parent = parent;
    child.branch->on_later_side = on_later_side;
  } else {
    child.leaf->parent = parent;
    child.leaf->on_later_side = on_later_side;
  }
}

auto EventQueue::ForgetIfEmpty(TimeSlot& slot) -> bool {
  return !slot.FirstPending(kEveryRegion).has_value();
}

}  // namespace lyra::runtime

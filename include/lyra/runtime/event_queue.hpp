#pragma once

#include <cstddef>
#include <cstdint>
#include <deque>
#include <optional>
#include <vector>

#include "lyra/base/time.hpp"
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/time_slot.hpp"

namespace lyra::runtime {

// The simulation's event queue (LRM 4.4, 38.36): its events divided first by
// time, into the slot of the current time and the slots of the later times
// something was placed in.
//
// Nearly every event -- a wake, a nonblocking write with no delay -- lands in
// the current slot, which is reached without looking anything up and is one
// object for the whole run, so whatever places what an occurrence wakes may
// keep the queue it places in. Time moves on by moving the events of the
// earliest later slot holding any into the current one, region by region and
// in the order each region's were placed, a list joined to a list. The later
// slot, empty then, is kept to be used again, so a clock that names a new time
// on every edge allocates nothing.
//
// The later slots are found by their time, and a clock names a new time on
// every edge while a timeout names one it most often never reaches, so finding
// a time's slot, reaching the earliest and letting one go each cost the bits of
// a time rather than the number of times held. The times are a crit-bit tree --
// a PATRICIA trie over a time's bits -- whose every branch splits its times on
// the highest bit in which they differ, so the leftmost leaf is the earliest
// time and the leaves from left to right are the times in order. The earliest
// later time is held apart from the tree, where one named earlier than every
// time the tree holds is kept, as a heap keeps its least element at the root
// and Linux's timer queue keeps its next expiry: a clock names the time of its
// next edge, which is then the earliest of all, so a step reaches it and lets
// it go without making or taking out a branch.
//
// Taking back what a slot holds -- the delay of a process stopped or killed
// before its time came -- unlinks it from its queue without telling the slot,
// which keeps taking back a constant-time unlink. A later slot left holding
// nothing stays until it is looked at again: as time reaches it, which passes
// it over (LRM 4.5), or as time moves on once the later slots held have
// doubled since the last look, which lets go of every one left empty. So as
// time moves on, the later slots held are fewer than twice the most that held
// events at any one look, or than a few dozen, however many events were taken
// back, and the looking costs a constant amount for each slot named.
class EventQueue {
 public:
  explicit EventQueue(EffectStorage& storage);
  EventQueue(const EventQueue&) = delete;
  auto operator=(const EventQueue&) -> EventQueue& = delete;
  EventQueue(EventQueue&&) = delete;
  auto operator=(EventQueue&&) -> EventQueue& = delete;
  ~EventQueue() = default;

  [[nodiscard]] auto Current() -> TimeSlot& {
    return current_;
  }
  [[nodiscard]] auto Current() const -> const TimeSlot& {
    return current_;
  }

  // The slot of the later time `when`, made where none is held.
  auto Later(SimTime when) -> TimeSlot&;

  // Moves every event of the earliest later slot that holds any into the
  // current one, and answers its time, or none where no later slot holds
  // anything. The current slot must hold nothing by then. Every later slot
  // passed over for holding nothing is let go, and every one left empty is too
  // once twice as many are held as were after the last look.
  auto MoveToEarliest() -> std::optional<SimTime>;

  // The times of the later slots that hold events, earliest first.
  [[nodiscard]] auto LaterTimesHolding() const -> std::vector<SimTime>;

  // How many later slots are held, those left empty included.
  [[nodiscard]] auto LaterSlotsHeld() const noexcept -> std::size_t {
    return later_held_;
  }

 private:
  struct Branch;
  struct Leaf;

  // What hangs at one side of a branch, or at the root: a branch or a leaf,
  // and neither at the root of no times.
  struct Child {
    Branch* branch = nullptr;
    Leaf* leaf = nullptr;
  };

  struct Branch {
    // Where the times whose bit `bit` is clear hang, and where those whose bit
    // is set do.
    Child earlier;
    Child later;
    // The branch this hangs under, none at the root, and on which side.
    Branch* parent = nullptr;
    bool on_later_side = false;
    std::uint8_t bit = 0;
    // The next branch kept to be used again, while this is one.
    Branch* next_spare = nullptr;

    auto Side(bool later_side) -> Child& {
      return later_side ? later : earlier;
    }
  };

  struct Leaf {
    explicit Leaf(EffectStorage& storage) : slot(storage) {
    }

    SimTime at = 0;
    Branch* parent = nullptr;
    bool on_later_side = false;
    // The next leaf kept to be used again, while this is one.
    Leaf* next_spare = nullptr;
    // The slot of the time, which a leaf keeps when it is let go, empty, so a
    // leaf used again comes with one.
    TimeSlot slot;
  };

  // How many later slots are held before the first look for emptied ones, so
  // a run that names a few times never looks.
  static constexpr std::size_t kHeldBeforeFirstLook = 64;

  [[gnu::noinline]] void LetGoOfEmptied();
  // A leaf of the time `when`, which no leaf holds, held apart as the earliest.
  auto HoldAsEarliest(SimTime when) -> TimeSlot&;
  // Hangs `leaf`, whose time the tree does not hold, in the tree, beside
  // `reached`, the leaf a descent by its time's bits reaches, none where the
  // tree holds no time.
  void Hang(Leaf& leaf, Leaf* reached);
  // Takes `leaf` out of the tree, or from where the earliest is held, and keeps
  // it, and the branch it was a child of, to be used again.
  void LetGo(Leaf& leaf);
  // The child of `parent` on the side `on_later_side`, or the root where there
  // is no parent.
  auto ChildAt(Branch* parent, bool on_later_side) -> Child&;
  // A leaf or a branch kept to be used again, or a new one.
  auto TakeLeaf() -> Leaf&;
  auto TakeBranch() -> Branch&;
  [[gnu::cold]] [[gnu::noinline]] auto MakeLeaf() -> Leaf&;
  [[gnu::cold]] [[gnu::noinline]] auto MakeBranch() -> Branch&;

  // The later leaves in time order: the one held apart as the earliest, where
  // there is one, then the tree's from left to right.
  [[nodiscard]] auto First() const -> Leaf* {
    return earliest_ != nullptr ? earliest_ : Leftmost(root_);
  }
  [[nodiscard]] auto After(const Leaf& leaf) const -> Leaf* {
    return &leaf == earliest_ ? Leftmost(root_) : Next(leaf);
  }

  // The leaf a descent from `child` by the bits of `when` reaches, none where
  // nothing hangs there.
  [[nodiscard]] static auto Reach(Child child, SimTime when) -> Leaf*;
  [[nodiscard]] static auto Leftmost(Child child) -> Leaf*;
  // The tree's leaf after `leaf` from left to right, none after the last.
  [[nodiscard]] static auto Next(const Leaf& leaf) -> Leaf*;
  // Records that `child` hangs under `parent` on the side `on_later_side`.
  static void Reparent(Child child, Branch* parent, bool on_later_side);
  // Whether `slot` holds no event, forgetting the marks of the regions found
  // empty on the way, so a slot found empty is left with none.
  static auto ForgetIfEmpty(TimeSlot& slot) -> bool;

  EffectStorage* storage_;
  TimeSlot current_;
  // Every leaf and branch ever made, each at an address that never moves.
  std::deque<Leaf> leaves_;
  std::deque<Branch> branches_;
  Child root_;
  // The earliest later time, where it is held apart: earlier than every time
  // the tree holds.
  Leaf* earliest_ = nullptr;
  std::size_t later_held_ = 0;
  std::size_t next_look_at_ = kHeldBeforeFirstLook;
  Leaf* spare_leaves_ = nullptr;
  Branch* spare_branches_ = nullptr;
  // The leaves a look found empty.
  std::vector<Leaf*> emptied_;
};

}  // namespace lyra::runtime

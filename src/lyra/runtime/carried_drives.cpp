#include "lyra/runtime/carried_drives.hpp"

#include <memory>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/bound_members.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/source_follower.hpp"
#include "lyra/runtime/var.hpp"

namespace lyra::runtime {

CarriedDriveTarget::CarriedDriveTarget() = default;
CarriedDriveTarget::~CarriedDriveTarget() = default;

CarriedDrives::Drive::Drive() : Schedulable(SchedulableKind::kCarriedDrive) {
}
CarriedDrives::Drive::~Drive() = default;

auto CarriedDrives::Drive::Context() -> ExecutionContext {
  return ExecutionContext{};
}

auto CarriedDrives::Drive::RunQueued(RuntimeEffects& effects) -> bool {
  driver_(effects, object_->storage);
  return false;
}

CarriedDrives::CarriedDrives() : Schedulable(SchedulableKind::kCarriedDrives) {
}
CarriedDrives::~CarriedDrives() = default;

void CarriedDrives::Add(
    CarriedDriveTarget& target, const ErasedReference& member,
    WholeDriver driver, CarriedObject object, WrittenStorage written) {
  Drive& drive = drives_.emplace_back();
  drive.target_ = &target;
  drive.member_ = &member;
  drive.driver_ = std::move(driver);
  drive.written_ = written;
  std::visit(
      Overloaded{
          [&](const ErasedReference& variable) {
            drive.object_ = &drive.variable_.emplace(variable);
          },
          [&](const ErasedReference* named) { drive.object_ = named; }},
      object);
  by_member_.emplace(&member, &drive);
}

auto CarriedDrives::DriveOf(const ErasedReference& member) const -> Drive* {
  const auto at = by_member_.find(&member);
  return at != by_member_.end() ? at->second : nullptr;
}

auto CarriedDrives::Context() const -> ExecutionContext {
  return context_;
}

// A target that shows nothing is given what the object holds at the turn, as
// the assignment's first evaluation gives it, and the first such target of an
// object that its drive alone writes is what the object's later drives show.
auto CarriedDrives::RunQueued(RuntimeEffects& effects) -> bool {
  turn_taken_ = true;
  std::unordered_map<const void*, Drive*> publishers;
  for (Drive& drive : drives_) {
    if (drive.may_show_) {
      const ErasedReference* const shown = ShownAtTheTurn(drive, publishers);
      if (shown != nullptr && drive.target_->ShowSource(*shown)) {
        continue;
      }
    }
    if (!drive.target_->FollowSource()) {
      continue;
    }
    drive.driver_(effects, drive.object_->storage);
    Follow(drive);
    if (WrittenByOneDesignDriver(*drive.member_)) {
      publishers.try_emplace(ObjectKey(*drive.object_), &drive);
    }
  }
  for (const ErasedReference* member :
       std::exchange(watched_before_turn_, {})) {
    StopShowing(effects.Bound().ShowingBesides(*member));
  }
  return false;
}

void CarriedDrives::FollowSource(Drive& drive) const {
  if (!drive.may_show_) {
    return;
  }
  drive.may_show_ = false;
  // Before the drivers' turn nothing shows an object yet, and the turn asks
  // the target to follow it.
  if (!turn_taken_) {
    return;
  }
  // A target showing the object holds what it showed once it stops, which is
  // what the object holds, so it is given nothing until the object changes; a
  // value written into it meanwhile lasts until then (LRM 38.34).
  if (drive.follower_ == nullptr && drive.target_->FollowSource()) {
    Follow(drive);
  }
}

auto CarriedDrives::ShownAtTheTurn(
    const Drive& drive,
    const std::unordered_map<const void*, Drive*>& publishers)
    -> const ErasedReference* {
  if (WrittenByOneDesignDriver(*drive.object_)) {
    return drive.object_;
  }
  const auto at = publishers.find(ObjectKey(*drive.object_));
  if (at == publishers.end() ||
      !WrittenByOneDesignDriver(*at->second->member_)) {
    return nullptr;
  }
  return at->second->member_;
}

auto CarriedDrives::ObjectKey(const ErasedReference& object) -> const void* {
  if (object.member != nullptr) {
    return object.member;
  }
  return object.storage;
}

// Storage no member names is shown by nothing else.
void CarriedDrives::WatchedAtTheOccurrence(const ErasedReference& through) {
  const ErasedReference* const member = through.member;
  if (member == nullptr) {
    return;
  }
  if (!turn_taken_) {
    watched_before_turn_.push_back(member);
    return;
  }
  StopShowing(current_runtime().Bound().ShowingBesides(*member));
}

void CarriedDrives::StopShowingBelow(const ErasedReference& member) const {
  StopShowing(current_runtime().Bound().ShowingThrough(member));
}

void CarriedDrives::Deposit(const ErasedReference& reference) const {
  if (reference.member == nullptr) {
    return;
  }
  StopShowingBelow(*reference.member);
  Pin(reference);
}

// A reference that is no member, or names one no drive gives an object, names
// storage that stays where it is.
void CarriedDrives::Pin(const ErasedReference& reference) const {
  if (reference.member == nullptr) {
    return;
  }
  if (Drive* const drive = DriveOf(*reference.member); drive != nullptr) {
    FollowSource(*drive);
  }
}

void CarriedDrives::StopShowing(
    std::span<const ErasedReference* const> targets) const {
  for (const ErasedReference* target : targets) {
    FollowSource(*DriveOf(*target));
  }
}

// What the update writes is new to the order the reactions run in, which takes
// it as a writer of its own.
void CarriedDrives::Follow(Drive& drive) {
  drive.follower_ = std::make_unique<SourceFollower>(
      *drive.object_, static_cast<Schedulable*>(&drive), drive.written_);
  AsRuntime(current_runtime()).MarkReactionOrderStale();
}

// A member names storage its own driver writes: a net's value, which the net
// answers for, or a variable a drive the run carries writes, which the bound
// members answer for. Along a chain the answer holds whichever hop took its
// turn first, since a member names another's storage only once that hop has
// passed the same test.
auto CarriedDrives::WrittenByOneDesignDriver(const ErasedReference& object)
    -> bool {
  if (object.member == nullptr) {
    return false;
  }
  return std::visit(
      Overloaded{
          [](std::monostate) { return false; },
          [&](const HeldByVariable&) {
            return current_runtime().Bound().WrittenByOneDesignDriver(
                *object.member);
          },
          [](const GcObject*) { return false; },
          [](const HeldByNet& net) {
            return net.holding->carried->WrittenByOneDesignDriver();
          }},
      object.holder);
}

}  // namespace lyra::runtime

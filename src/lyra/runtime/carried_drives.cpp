#include "lyra/runtime/carried_drives.hpp"

#include <memory>
#include <unordered_map>
#include <unordered_set>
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
            VariableCell* const* const cell =
                std::get_if<VariableCell*>(&variable.holder);
            if (cell != nullptr && variable.whole) {
              (*cell)->AllowSharing();
            }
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
// The first target to show a variable is what its later drives show too, so
// one target is all a write that detaches them has to move. A variable the
// turn leaves unshared is never shared.
auto CarriedDrives::RunQueued(RuntimeEffects& effects) -> bool {
  turn_taken_ = true;
  std::unordered_map<const void*, Drive*> publishers;
  std::unordered_set<const void*> carried;
  for (Drive& drive : drives_) {
    const bool first_of_its_object =
        carried.insert(ObjectKey(*drive.object_)).second;
    if (drive.may_show_) {
      const Shown shown =
          ShownAtTheTurn(drive, publishers, first_of_its_object);
      if (shown.source != nullptr && drive.target_->ShowSource(*shown.source)) {
        if (shown.shared != nullptr) {
          shown.shared->Share();
          shared_by_.emplace(shown.shared, &drive);
          publishers.emplace(ObjectKey(*shown.source), &drive);
        }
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
  for (Drive& drive : drives_) {
    if (VariableCell* const* variable =
            std::get_if<VariableCell*>(&drive.object_->holder);
        variable != nullptr) {
      (*variable)->ForbidSharing();
    }
  }
  places_watched_before_turn_.clear();
  for (const ErasedReference* member :
       std::exchange(members_watched_before_turn_, {})) {
    StopShowing(effects.Bound().ShowingBesides(*member));
  }
  return false;
}

void CarriedDrives::FollowSource(Drive& drive) {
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

// A variable a procedural continuous assignment holds is written by it as well,
// and one a waiter run at the occurrence watches is read before any drive gives
// its change onward. Only a variable's first drive may share it, so a target
// following it comes after the one sharing it, as the drives are written.
auto CarriedDrives::ShownAtTheTurn(
    const Drive& drive,
    const std::unordered_map<const void*, Drive*>& publishers,
    bool first_of_its_object) const -> Shown {
  if (WrittenByOneDesignDriver(*drive.object_)) {
    return {.source = drive.object_};
  }
  if (const auto at = publishers.find(ObjectKey(*drive.object_));
      at != publishers.end()) {
    return WrittenByOneDesignDriver(*at->second->member_)
               ? Shown{.source = at->second->member_}
               : Shown{};
  }
  VariableCell* const* variable =
      std::get_if<VariableCell*>(&drive.object_->holder);
  if (!first_of_its_object || variable == nullptr ||
      !(*variable)->MayBeShared() || (*variable)->OverridesWrites() ||
      places_watched_before_turn_.contains(*variable)) {
    return {};
  }
  return {.source = drive.object_, .shared = *variable};
}

// The target showing the variable keeps what it shows and follows the
// variable from here on, and every other target goes on showing that one.
void CarriedDrives::Detach(VariableCell& variable) {
  const auto at = shared_by_.find(&variable);
  if (at == shared_by_.end()) {
    return;
  }
  Drive& drive = *at->second;
  shared_by_.erase(at);
  FollowSource(drive);
}

auto CarriedDrives::ObjectKey(const ErasedReference& object) -> const void* {
  if (object.member != nullptr) {
    return object.member;
  }
  return object.storage;
}

// Storage reached through a member may be another's that the member's own
// target shows, and the waiter watches that target, so only the targets besides
// it stop -- which, where it shows a variable it shares, has it follow first.
// Storage reached otherwise is the variable itself, which is shared only at
// the drivers' turn, so one detached once a waiter watches it is never shared
// again.
void CarriedDrives::WatchedAtTheOccurrence(
    const Observable& watched, const ErasedReference* member) {
  if (member != nullptr) {
    if (!turn_taken_) {
      members_watched_before_turn_.push_back(member);
      return;
    }
    StopShowing(current_runtime().Bound().ShowingBesides(*member));
    return;
  }
  if (!turn_taken_) {
    places_watched_before_turn_.insert(&watched);
    return;
  }
  if (const auto at = shared_by_.find(&watched); at != shared_by_.end()) {
    std::get<VariableCell*>(at->second->object_->holder)->Detach();
  }
}

void CarriedDrives::StopShowingBelow(const ErasedReference& member) {
  StopShowing(current_runtime().Bound().ShowingThrough(member));
}

void CarriedDrives::Deposit(const ErasedReference& reference) {
  if (reference.member == nullptr) {
    return;
  }
  StopShowingBelow(*reference.member);
  Pin(reference);
}

// A reference that is no member, or names one no drive gives an object, names
// storage that stays where it is.
void CarriedDrives::Pin(const ErasedReference& reference) {
  if (reference.member == nullptr) {
    return;
  }
  if (Drive* const drive = DriveOf(*reference.member); drive != nullptr) {
    FollowSource(*drive);
  }
}

void CarriedDrives::StopShowing(
    std::span<const ErasedReference* const> targets) {
  for (const ErasedReference* target : targets) {
    FollowSource(*DriveOf(*target));
  }
}

// What the update writes is new to the order the reactions run in, which takes
// it as a writer of its own. The updates of one object run in the order their
// drives came to follow it, and a target sharing the object is its first
// drive's, so that target follows first.
void CarriedDrives::Follow(Drive& drive) {
  if (VariableCell* const* variable =
          std::get_if<VariableCell*>(&drive.object_->holder);
      variable != nullptr && shared_by_.contains(*variable)) {
    (*variable)->Detach();
  }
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
          [&](const VariableCell*) {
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

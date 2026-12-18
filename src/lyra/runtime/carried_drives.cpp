#include "lyra/runtime/carried_drives.hpp"

#include <memory>
#include <utility>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/source_follower.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/support/region.hpp"

namespace lyra::runtime {

CarriedDriveTarget::CarriedDriveTarget() = default;
CarriedDriveTarget::~CarriedDriveTarget() = default;

CarriedDrives::CarriedDrives() : Schedulable(SchedulableKind::kCarriedDrives) {
}
CarriedDrives::~CarriedDrives() = default;

auto CarriedDrives::Add(
    CarriedDriveTarget& target, WholeDriver driver, CarriedObject object,
    WrittenStorage written) -> Drive& {
  Drive& drive = drives_.emplace_back();
  drive.target_ = &target;
  drive.driver_ = std::move(driver);
  drive.written_ = written;
  std::visit(
      Overloaded{
          [&](const ErasedReference& variable) {
            drive.object_ = &drive.variable_.emplace(variable);
          },
          [&](const ErasedReference* member) { drive.object_ = member; }},
      object);
  return drive;
}

auto CarriedDrives::Context() const -> ExecutionContext {
  return context_;
}

auto CarriedDrives::RunQueued(RuntimeEffects& effects) -> bool {
  turn_taken_ = true;
  for (Drive& drive : drives_) {
    if (drive.may_show_ ? drive.target_->ShowSource()
                        : !drive.target_->FollowSource(*drive.object_)) {
      continue;
    }
    drive.driver_(effects, drive.object_->storage);
    Follow(drive);
  }
  return false;
}

void CarriedDrives::FollowEverySource() {
  if (every_source_followed_) {
    return;
  }
  every_source_followed_ = true;
  for (Drive& drive : drives_) {
    FollowSource(drive);
  }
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
  if (drive.follower_ == nullptr &&
      drive.target_->FollowSource(*drive.object_)) {
    Follow(drive);
  }
}

void CarriedDrives::Follow(Drive& drive) {
  drive.follower_ = std::make_unique<SourceFollower>(
      *drive.object_, OwnedCall([&drive] { Update(drive); }), drive.written_);
}

void CarriedDrives::Update(Drive& drive) {
  RuntimeEffects& runtime = current_runtime();
  if (AsRuntime(runtime).ExecutingActiveRegionSet()) {
    drive.driver_(runtime, drive.object_->storage);
    return;
  }
  if (drive.update_waiting_) {
    return;
  }
  drive.update_waiting_ = true;
  runtime.Submit(runtime.Now(), support::Region::kActive, [&drive] {
    drive.update_waiting_ = false;
    drive.driver_(current_runtime(), drive.object_->storage);
  });
}

}  // namespace lyra::runtime

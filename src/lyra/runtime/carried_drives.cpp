#include "lyra/runtime/carried_drives.hpp"

#include <memory>
#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/source_follower.hpp"
#include "lyra/runtime/var.hpp"

namespace lyra::runtime {

CarriedDriveNet::CarriedDriveNet() = default;
CarriedDriveNet::~CarriedDriveNet() = default;

CarriedDrives::CarriedDrives() : Schedulable(SchedulableKind::kCarriedDrives) {
}
CarriedDrives::~CarriedDrives() = default;

auto CarriedDrives::Add(
    CarriedDriveNet& net, WholeDriver driver, CarriedObject object,
    WrittenStorage written) -> const ErasedReference& {
  Drive& drive = drives_.emplace_back(
      Drive{
          .net = &net,
          .driver = std::move(driver),
          .written = written,
          .variable = std::nullopt,
          .object = nullptr,
          .follower = nullptr});
  std::visit(
      Overloaded{
          [&](const ErasedReference& variable) {
            drive.object = &drive.variable.emplace(variable);
          },
          [&](const ErasedReference* member) { drive.object = member; }},
      object);
  return *drive.object;
}

auto CarriedDrives::Context() const -> ExecutionContext {
  return context_;
}

auto CarriedDrives::RunQueued(RuntimeEffects& effects) -> bool {
  for (Drive& drive : drives_) {
    if (drive.net->ShowSource()) {
      continue;
    }
    drive.driver(effects, drive.object->storage);
    drive.follower = std::make_unique<SourceFollower>(
        *drive.object, OwnedCall([&drive] {
          drive.driver(current_runtime(), drive.object->storage);
        }),
        drive.written);
  }
  return false;
}

}  // namespace lyra::runtime

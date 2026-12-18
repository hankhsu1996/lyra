#include "lyra/runtime/object_ref.hpp"

#include <memory>
#include <utility>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/class_definition.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

namespace {

// Ends an object once its last reference goes, where it was handed over to
// the code that created it. An instance of the design hierarchy never is: its
// parent owns it alone and ends it, so its own end does nothing.
struct EndHandedOver {
  bool handed_over = false;

  void operator()(GcObject* object) const noexcept {
    if (handed_over) {
      EndObject(object);
    }
  }
};

}  // namespace

struct GcObject::Watchers {
  Observable properties;
  IntrusiveHList<WaitMembership> expiry;
};

GcObject::GcObject() : creators_share_(this, EndHandedOver{}) {
}

GcObject::GcObject(const abi::ObjectDefinition& definition)
    : ObjectHeader{.definition = &definition},
      creators_share_(this, EndHandedOver{}) {
}

// What reached this object through a weak reference is handed over to be told
// once the object is gone; what watched its properties is let go of, nothing
// having changed for it.
GcObject::~GcObject() {
  if (watchers_ != nullptr) {
    HandOverExpiry(watchers_->expiry);
  }
}

auto GcObject::TakeCreatorsShare() -> std::shared_ptr<GcObject> {
  if (creators_share_ == nullptr) {
    throw InternalError(
        "GcObject: an object is handed to the code that built it twice -- "
        "please report this as a bug");
  }
  std::get_deleter<EndHandedOver>(creators_share_)->handed_over = true;
  return std::move(creators_share_);
}

auto GcObject::WatchersOf() -> Watchers& {
  if (watchers_ == nullptr) {
    watchers_ = std::make_unique<Watchers>();
  }
  return *watchers_;
}

auto GcObject::EventSource() -> Observable& {
  return WatchersOf().properties;
}

auto GcObject::Expiry() -> IntrusiveHList<WaitMembership>& {
  return WatchersOf().expiry;
}

auto GcObject::Modes() -> RandomizationModes& {
  if (modes_ == nullptr) {
    modes_ = std::make_unique<RandomizationModes>();
  }
  return *modes_;
}

void GcObject::CopyModesOf(const GcObject& source) {
  if (source.modes_ != nullptr) {
    modes_ = std::make_unique<RandomizationModes>(*source.modes_);
  }
}

auto GcObject::Watched() const -> bool {
  return watchers_ != nullptr && watchers_->properties.HasEnrolled();
}

void GcObject::PublishToWatchers() {
  if (Watched()) {
    current_runtime().WakeParkedOn(
        watchers_->properties, PartPath{}, Change::Whole());
  }
}

void EndOwnedObject::operator()(GcObject* object) const noexcept {
  EndObject(object);
}

auto AdoptObject(GcObject* object) -> value::ObjectRef {
  return RefToObject(object->TakeCreatorsShare());
}

auto SelfHandle(GcObject* self) -> value::ObjectRef {
  return RefToObject(self->shared_from_this());
}

}  // namespace lyra::runtime

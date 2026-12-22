#include "lyra/runtime/object_ref.hpp"

#include <algorithm>
#include <memory>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/class_definition.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/value/any_value.hpp"
#include "lyra/value/value_type.hpp"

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

// What one property of an object held before the time slot `slot` first wrote
// the object: the storage it lies in, which is what a read of it names, and a
// copy of what that held, laid out as the property's type lays it out.
struct KeptProperty {
  const void* live = nullptr;
  const value::ValueType* type = nullptr;
  value::AnyValue held;
};

// What an object keeps for the sampled reads of its class (LRM 16.5.1): the
// last time slot that wrote it, or that made it, and what each property those
// reads read held before that slot first wrote it.
struct KeptProperties {
  SimTime slot = 0;
  std::vector<KeptProperty> kept;
};

// Whether a class of the lineage `definition` starts reads the sampled value of
// a property of its objects. Each class states only what its own bodies read,
// so that a class extending another depends on what the other declares and
// never on what its bodies read.
auto LineageKeepsSampled(const abi::ObjectDefinition* definition) -> bool {
  for (const abi::ObjectDefinition* at = definition; at != nullptr;
       at = at->base) {
    if (at->class_object != nullptr &&
        at->class_object->keep_sampled != nullptr) {
      return true;
    }
  }
  return false;
}

// Has `object` keep what each class of its lineage reads the sampled value of.
// A property two classes read is kept once, by the first to keep it.
void KeepWhatTheLineageSamples(GcObject* object) {
  for (const abi::ObjectDefinition* at = object->definition; at != nullptr;
       at = at->base) {
    if (at->class_object != nullptr &&
        at->class_object->keep_sampled != nullptr) {
      at->class_object->keep_sampled(object);
    }
  }
}

}  // namespace

struct GcObject::Watchers {
  Observable properties;
  IntrusiveHList<WaitMembership> expiry;
  std::optional<KeptProperties> sampled;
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
  return Samples() ||
         (watchers_ != nullptr && watchers_->properties.HasEnrolled());
}

void GcObject::PublishToWatchers() {
  if (watchers_->properties.HasEnrolled()) {
    current_runtime().WakeParkedOn(
        watchers_->properties, PartPath{}, Change::Whole());
  }
}

void GcObject::StartSampling() {
  if (!LineageKeepsSampled(definition)) {
    return;
  }
  WatchersOf().sampled.emplace(
      KeptProperties{.slot = current_runtime().Now(), .kept = {}});
  KeepWhatTheLineageSamples(this);
}

auto GcObject::Samples() const -> bool {
  return watchers_ != nullptr && watchers_->sampled.has_value();
}

void GcObject::BeforeWrite() {
  if (!Samples()) {
    return;
  }
  KeptProperties& sampled = *watchers_->sampled;
  const SimTime now = current_runtime().Now();
  if (sampled.slot == now) {
    return;
  }
  sampled.slot = now;
  sampled.kept.clear();
  KeepWhatTheLineageSamples(this);
}

void GcObject::KeepSampled(const void* property, const value::ValueType& type) {
  if (!Samples()) {
    throw InternalError(
        "GcObject: an object keeps a sampled property while nothing samples "
        "its properties -- please report this as a bug");
  }
  std::vector<KeptProperty>& kept = watchers_->sampled->kept;
  if (std::ranges::contains(kept, property, &KeptProperty::live)) {
    return;
  }
  kept.push_back(
      KeptProperty{
          .live = property,
          .type = &type,
          .held = value::AnyValue::CopyOf(type, property)});
}

auto GcObject::Preponed(const void* storage) const -> const void* {
  if (!Samples() || watchers_->sampled->slot != current_runtime().Now()) {
    return storage;
  }
  for (const KeptProperty& kept : watchers_->sampled->kept) {
    if (const auto offset =
            value::OffsetWithin(kept.live, kept.type->Size(), storage)) {
      return value::Offset(kept.held.Bytes(), *offset);
    }
  }
  throw InternalError(
      "GcObject: a sampled read names a property the object's class keeps no "
      "sampled value of -- please report this as a bug");
}

void EndOwnedObject::operator()(GcObject* object) const noexcept {
  EndObject(object);
}

auto AdoptObject(GcObject* object) -> value::ObjectRef {
  value::ObjectRef held = RefToObject(object->TakeCreatorsShare());
  object->StartSampling();
  return held;
}

auto SelfHandle(GcObject* self) -> value::ObjectRef {
  return RefToObject(self->shared_from_this());
}

}  // namespace lyra::runtime

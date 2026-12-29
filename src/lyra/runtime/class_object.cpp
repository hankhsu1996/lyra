#include "lyra/runtime/class_object.hpp"

#include <cstdint>
#include <optional>
#include <type_traits>

#include "lyra/abi/records.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

ClassObject::ClassObject()
    : generator_(current_runtime().Running().ObjectGenerator()) {
}

ClassObject::ClassObject(
    const abi::ObjectDefinition& definition, DrawRng generator)
    : GcObject(definition), generator_(generator) {
}

ClassObject::~ClassObject() = default;

namespace {

// What the definition of `object`'s class states of it.
auto ClassObjectInfoOf(const GcObject& object) -> const abi::ClassObjectInfo& {
  const abi::ClassObjectInfo* info = object.definition->class_object;
  if (info == nullptr) {
    throw InternalError(
        "ClassObject: a class object has a definition that states nothing of "
        "what only its class answers -- please report this as a bug");
  }
  return *info;
}

// The body `entry` of the object's class's randomization, entered on the
// object with `args` after it, or nothing where the class states none.
template <typename... Params>
void EnterRandomization(
    GcObject& object,
    void (*abi::ClassObjectInfo::*entry)(GcObject*, Params...),
    std::type_identity_t<Params>... args) {
  if (const auto body = ClassObjectInfoOf(object).*entry; body != nullptr) {
    body(&object, args...);
  }
}

}  // namespace

void ObjectRandVariables(
    GcObject& object, const value::ObjectRef& problem,
    base::SourceLocation at) {
  EnterRandomization(
      object, &abi::ClassObjectInfo::rand_variables, problem, at);
}

void ObjectConstrain(GcObject& object, const value::ObjectRef& problem) {
  EnterRandomization(object, &abi::ClassObjectInfo::constrain, problem);
}

void ObjectRandObjects(
    GcObject& object, const value::ObjectRef& problem,
    base::SourceLocation at) {
  EnterRandomization(object, &abi::ClassObjectInfo::rand_objects, problem, at);
}

void BuiltinPreRandomize() {
}

void BuiltinPostRandomize() {
}

void ObjectPreRandomize(GcObject* object) {
  EnterRandomization(*object, &abi::ClassObjectInfo::pre_randomize);
}

void ObjectPostRandomize(GcObject* object) {
  EnterRandomization(*object, &abi::ClassObjectInfo::post_randomize);
}

void ObjectSrandom(ClassObject* object, const value::ConstIntegralView& seed) {
  object->Generator().Reseed(
      RandomSeed{static_cast<std::uint32_t>(value::ToInt64(seed))});
}

auto ObjectGetRandstate(ClassObject* object) -> value::String {
  return value::String::FromLiteralText(object->Generator().StateText());
}

void ObjectSetRandstate(
    ClassObject* object, const value::String& state, base::SourceLocation at) {
  const std::optional<DrawRng> restored = DrawRng::FromStateText(state.View());
  if (!restored.has_value()) {
    const base::SourceLocationScope bound(at);
    throw SimulationError(
        "'set_randstate' was given a state that no 'get_randstate' returned");
  }
  object->Generator() = *restored;
}

auto CloneObject(ClassObject* source, base::SourceLocation at)
    -> value::ObjectRef {
  const auto clone = ClassObjectInfoOf(*source).clone;
  if (clone == nullptr) {
    throw InternalError(
        "CloneObject: an object of a class no source text can copy is copied "
        "-- please report this as a bug");
  }
  value::ObjectRef made;
  clone(source, &made, at);
  auto* copy = made.Get<ClassObject>();
  copy->Generator() = source->Generator();
  copy->CopyModesOf(*source);
  return made;
}

}  // namespace lyra::runtime

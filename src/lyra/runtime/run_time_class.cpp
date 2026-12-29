#include "lyra/runtime/run_time_class.hpp"

#include <algorithm>
#include <compare>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/value/object_ref.hpp"

namespace lyra::runtime {

namespace {

// Links `cls` where the run has not yet, by its class's definition, which
// links in turn what `cls` extends and implements.
void EnsureLinked(RunTimeClass* cls) {
  switch (cls->state) {
    case RunTimeClass::State::kLoaded:
      cls->definition->link(cls);
      return;
    case RunTimeClass::State::kLinked:
    case RunTimeClass::State::kBeingInitialized:
    case RunTimeClass::State::kInitialized:
      return;
  }
  throw InternalError("EnsureLinked: unknown run-time class state");
}

void AddOnce(std::vector<RunTimeClass*>& into, RunTimeClass* cls) {
  if (!std::ranges::contains(into, cls)) into.push_back(cls);
}

// Gives the static properties of `cls` their declared values, once, after
// those of the classes it extends and of those its bodies name, so an
// initializer reading a property of either reads the value written for it
// (LRM 10.5 orders none of them). A request reaching a class already being
// initialized is one the class's own initialization made, and is answered by
// what it has written so far, as JLS 12.4.2 answers a recursive request.
void EnsureInitialized(RunTimeClass* cls) {
  switch (cls->state) {
    case RunTimeClass::State::kLoaded:
      throw InternalError(
          "run-time class: a class is initialized before the run linked it "
          "-- please report this as a bug");
    case RunTimeClass::State::kBeingInitialized:
    case RunTimeClass::State::kInitialized:
      return;
    case RunTimeClass::State::kLinked:
      break;
  }
  cls->state = RunTimeClass::State::kBeingInitialized;
  for (RunTimeClass* super : cls->primary_supers) {
    EnsureInitialized(super);
  }
  for (RunTimeClass* resolved : cls->resolved_classes) {
    EnsureInitialized(resolved);
  }
  if (cls->definition->initialize != nullptr) {
    cls->definition->initialize(cls);
  }
  cls->state = RunTimeClass::State::kInitialized;
}

}  // namespace

auto RunTimeClassDictionary::ByIdentity::operator()(
    const auto& a, const auto& b) const -> bool {
  const Identity left = Of(a);
  const Identity right = Of(b);
  if (const std::strong_ordering order =
          std::compare_three_way{}(left.definition, right.definition);
      order != 0) {
    return order < 0;
  }
  return std::ranges::lexicographical_compare(
      left.instances, right.instances, std::less<>{});
}

auto RunTimeClassDictionary::Load(
    const abi::ObjectDefinition* definition, std::span<Scope* const> instances)
    -> RunTimeClass* {
  const ByIdentity::Identity identity{
      .definition = definition, .instances = instances};
  if (const auto found = loaded_by_identity_.find(identity);
      found != loaded_by_identity_.end()) {
    return *found;
  }
  if (linked_) {
    throw InternalError(
        "run-time class: a class is first named after the run linked every "
        "one -- please report this as a bug");
  }
  RunTimeClass& loaded = loaded_.emplace_back(
      RunTimeClass{
          .definition = definition,
          .instances = {instances.begin(), instances.end()},
          .primary_supers = {},
          .transitive_interfaces = {},
          .resolved_classes = {},
          .statics = {},
          .state = RunTimeClass::State::kLoaded});
  loaded_by_identity_.insert(&loaded);
  return &loaded;
}

void RunTimeClassDictionary::Link() {
  // Linking one may load more, each added at the end, so the walk goes on
  // until it reaches the end as it stands then; no iterator survives an
  // addition, so it walks by position.
  std::size_t position = 0;
  while (position < loaded_.size()) {
    EnsureLinked(&loaded_[position]);
    ++position;
  }
  linked_ = true;
}

void RunTimeClassDictionary::Initialize() {
  for (RunTimeClass& cls : loaded_) {
    EnsureInitialized(&cls);
  }
}

auto LoadRunTimeClass(
    RuntimeEffects& runtime, const abi::ObjectDefinition* definition,
    std::span<Scope* const> instances) -> RunTimeClass* {
  return AsRuntime(runtime).LoadedRunTimeClasses().Load(definition, instances);
}

void InitializeRunTimeClasses(RuntimeEffects& runtime) {
  AsRuntime(runtime).LoadedRunTimeClasses().Initialize();
}

auto RunTimeClassInstance(
    const RunTimeClass* cls, std::int64_t position) noexcept -> Scope* {
  return cls->instances[static_cast<std::size_t>(position)];
}

auto RunTimeClassResolvedClass(
    const RunTimeClass* cls, std::int64_t position) noexcept -> RunTimeClass* {
  return cls->resolved_classes[static_cast<std::size_t>(position)];
}

auto RunTimeClassPrimarySuper(
    const RunTimeClass* cls, std::int64_t depth) noexcept -> RunTimeClass* {
  return cls->primary_supers[static_cast<std::size_t>(depth)];
}

auto RunTimeClassStatics(const RunTimeClass* cls) noexcept -> GcObject* {
  return ObjectRootOf(cls->statics);
}

void LinkRunTimeClass(
    RunTimeClass* cls, RunTimeClass* base,
    std::span<RunTimeClass* const> local_interfaces,
    std::span<RunTimeClass* const> resolved_classes, value::ObjectRef statics) {
  if (base != nullptr) {
    EnsureLinked(base);
    cls->primary_supers = base->primary_supers;
    cls->transitive_interfaces = base->transitive_interfaces;
  }
  cls->primary_supers.push_back(cls);
  for (RunTimeClass* iface : local_interfaces) {
    EnsureLinked(iface);
    for (RunTimeClass* reached : iface->transitive_interfaces) {
      AddOnce(cls->transitive_interfaces, reached);
    }
    AddOnce(cls->transitive_interfaces, iface);
  }
  cls->resolved_classes.assign(
      resolved_classes.begin(), resolved_classes.end());
  cls->statics = std::move(statics);
  cls->state = RunTimeClass::State::kLinked;
}

auto DynamicCastToRunTimeClass(
    const value::ObjectRef& ref, const RunTimeClass* cls) -> value::ObjectRef {
  switch (cls->state) {
    case RunTimeClass::State::kLoaded:
      throw InternalError(
          "run-time class: a cast asks about a class the run has not linked "
          "-- please report this as a bug");
    case RunTimeClass::State::kLinked:
    case RunTimeClass::State::kBeingInitialized:
    case RunTimeClass::State::kInitialized:
      break;
  }
  GcObject* object = ObjectRootOf(ref);
  if (object == nullptr) {
    return value::ObjectRef{};
  }
  if (object->definition == nullptr) {
    throw InternalError("run-time class: the value has no definition");
  }
  if (object->definition->run_time_class == nullptr) {
    return value::ObjectRef{};
  }
  const RunTimeClass* exact = object->definition->run_time_class(object);
  const std::size_t depth = cls->primary_supers.size() - 1;
  const bool is_of = (depth < exact->primary_supers.size() &&
                      exact->primary_supers[depth] == cls) ||
                     std::ranges::contains(exact->transitive_interfaces, cls);
  return is_of ? ref : value::ObjectRef{};
}

}  // namespace lyra::runtime

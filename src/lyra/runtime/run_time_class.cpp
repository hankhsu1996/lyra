#include "lyra/runtime/run_time_class.hpp"

#include <algorithm>
#include <compare>
#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <iterator>
#include <span>
#include <utility>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/class_definition.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/value/constant_span.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

namespace {

template <typename T>
auto ViewOf(const std::vector<T>& entries) -> value::ConstantSpan<T> {
  value::ConstantSpan<T> view;
  view.data = entries.data();
  view.size = entries.size();
  return view;
}

// Makes the static properties of `cls`, where it keeps any, each at the value
// its type starts with.
void Prepare(const abi::RunTimeClass* cls) {
  if (cls->prepare != nullptr) cls->prepare(cls);
}

// The run-time class `named` is, from a pattern filled in for `instances`,
// loaded into `dictionary` where the run has none yet; null where it names
// none.
auto Resolve(
    RunTimeClassDictionary& dictionary, const abi::RunTimeClassReference& named,
    std::span<Scope* const> instances) -> const abi::RunTimeClass* {
  if (named.definition == nullptr) return named.stated;
  std::vector<Scope*> applied_to;
  applied_to.reserve(named.positions.size);
  for (const std::int32_t position : named.positions.Entries()) {
    applied_to.push_back(instances[static_cast<std::size_t>(position)]);
  }
  return dictionary.Load(named.definition, named.pattern, applied_to);
}

// Links `loaded` from the pattern its specialization states.
void LinkFromPattern(LoadedRunTimeClass& loaded) {
  const abi::RunTimeClassPattern& pattern = *loaded.pattern;
  const auto resolve = [&](const abi::RunTimeClassReference& named) {
    return Resolve(*loaded.dictionary, named, loaded.instances);
  };
  // Each of `entries` with the run-time class it leaves to `classes`.
  const auto completed = [&](const auto& entries, const auto& classes) {
    std::vector whole(entries.Entries().begin(), entries.Entries().end());
    for (std::size_t i = 0; i < whole.size(); ++i) {
      whole[i].run_time_class = resolve(classes.Entries()[i]);
    }
    return whole;
  };
  for (const abi::RunTimeClassReference& named : pattern.declared.Entries()) {
    resolve(named);
  }
  for (const abi::RunTimeClassReference& named :
       pattern.resolved_classes.Entries()) {
    loaded.resolved_classes.push_back(resolve(named));
  }
  loaded.resolved_definitions =
      completed(pattern.resolved_definitions, pattern.definition_classes);
  loaded.resolved_methods =
      completed(pattern.resolved_methods, pattern.method_classes);
  loaded.resolved_statics =
      completed(pattern.resolved_statics, pattern.static_classes);
  loaded.cls.resolved_classes = ViewOf(loaded.resolved_classes);
  loaded.cls.resolved_definitions = ViewOf(loaded.resolved_definitions);
  loaded.cls.resolved_methods = ViewOf(loaded.resolved_methods);
  loaded.cls.resolved_statics = ViewOf(loaded.resolved_statics);
  loaded.cls.resolved_values = pattern.resolved_values;
  std::vector<const abi::RunTimeClass*> local_interfaces;
  for (const abi::RunTimeClassReference& named :
       pattern.local_interfaces.Entries()) {
    local_interfaces.push_back(resolve(named));
  }
  LinkRunTimeClass(&loaded.cls, resolve(pattern.base), local_interfaces);
}

// Links `cls` where the run loaded it and has not yet, which links in turn what
// `cls` extends and implements, and then prepares it.
void EnsureLinked(const abi::RunTimeClass* cls) {
  if (cls->loaded == nullptr) return;
  switch (cls->loaded->state) {
    case LoadedRunTimeClass::State::kLoaded:
      if (cls->loaded->pattern != nullptr) {
        LinkFromPattern(*cls->loaded);
      } else {
        cls->definition->link(cls);
      }
      Prepare(cls);
      return;
    case LoadedRunTimeClass::State::kLinked:
      return;
  }
  throw InternalError("EnsureLinked: unknown run-time class state");
}

void AddOnce(
    std::vector<const abi::RunTimeClass*>& into, const abi::RunTimeClass* cls) {
  if (!std::ranges::contains(into, cls)) into.push_back(cls);
}

// What lies `offset` bytes into `object`.
auto MemberAt(void* object, std::size_t offset) noexcept -> void* {
  return std::next(
      static_cast<std::byte*>(object), static_cast<std::ptrdiff_t>(offset));
}

// Where `object`, of a class that has run-time classes, keeps the one it was
// made of.
auto RunTimeClassOf(GcObject* object) -> const abi::RunTimeClass*& {
  return *static_cast<const abi::RunTimeClass**>(
      MemberAt(object, object->definition->run_time_class_offset));
}

auto ResolvedDefinitionAt(const abi::RunTimeClass* cls, std::int64_t position)
    -> const abi::ResolvedDefinition& {
  return cls->resolved_definitions
      .Entries()[static_cast<std::size_t>(position)];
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
  if (const std::strong_ordering order =
          std::compare_three_way{}(left.pattern, right.pattern);
      order != 0) {
    return order < 0;
  }
  return std::ranges::lexicographical_compare(
      left.instances, right.instances, std::less<>{});
}

auto RunTimeClassDictionary::Load(
    const abi::ObjectDefinition* definition,
    const abi::RunTimeClassPattern* pattern, std::span<Scope* const> instances)
    -> const abi::RunTimeClass* {
  const ByIdentity::Identity identity{
      .definition = definition, .pattern = pattern, .instances = instances};
  if (const auto found = loaded_by_identity_.find(identity);
      found != loaded_by_identity_.end()) {
    return *found;
  }
  if (linked_) {
    throw InternalError(
        "run-time class: a class is first named after the run linked every "
        "one -- please report this as a bug");
  }
  LoadedRunTimeClass& loaded = loaded_.emplace_back();
  loaded.dictionary = this;
  loaded.pattern = pattern;
  loaded.instances.assign(instances.begin(), instances.end());
  loaded.cls.name = pattern == nullptr ? nullptr : pattern->name;
  loaded.cls.definition = definition;
  loaded.cls.instances = ViewOf(loaded.instances);
  loaded.cls.prepare =
      pattern == nullptr ? definition->prepare : pattern->prepare;
  loaded.cls.statics = &loaded.statics;
  loaded.cls.loaded = &loaded;
  loaded_by_identity_.insert(&loaded.cls);
  return &loaded.cls;
}

void RunTimeClassDictionary::KeepStatics(
    const abi::RunTimeClass* cls, value::ObjectRef statics) {
  *cls->statics = ObjectRootOf(statics);
  statics_.push_back(std::move(statics));
}

void RunTimeClassDictionary::Link() {
  // Linking one may load more, each added at the end, so the walk goes on
  // until it reaches the end as it stands then; no iterator survives an
  // addition, so it walks by position.
  std::size_t position = 0;
  while (position < loaded_.size()) {
    EnsureLinked(&loaded_[position].cls);
    ++position;
  }
  linked_ = true;
}

void RunTimeClassDictionary::Initialize(const abi::RunTimeClass* cls) {
  if (cls->loaded != nullptr &&
      cls->loaded->state == LoadedRunTimeClass::State::kLoaded) {
    throw InternalError(
        "run-time class: a class is initialized before the run linked it "
        "-- please report this as a bug");
  }
  if (!initialized_.insert(cls).second) return;
  // The last of these is `cls`, whose request is already answered.
  for (const abi::RunTimeClass* super : cls->primary_supers.Entries()) {
    Initialize(super);
  }
  if (cls->definition->initialize != nullptr) {
    cls->definition->initialize(cls);
  }
}

void RunTimeClassDictionary::Register(const abi::RunTimeClass* cls) {
  if (cls->loaded != nullptr) {
    throw InternalError(
        "run-time class: a class the run loaded is registered as one the "
        "program states -- please report this as a bug");
  }
  stated_.push_back(cls);
  Prepare(cls);
}

void RunTimeClassDictionary::InitializeAll() {
  ForEach([&](const abi::RunTimeClass* cls) { Initialize(cls); });
}

void RunTimeClassDictionary::ActivateAll() {
  ForEach([](const abi::RunTimeClass* cls) {
    if (cls->definition->activate != nullptr) {
      cls->definition->activate(cls);
    }
  });
}

void RunTimeClassDictionary::ForEach(const auto& visit) const {
  for (const abi::RunTimeClass* cls : stated_) {
    visit(cls);
  }
  for (const LoadedRunTimeClass& loaded : loaded_) {
    visit(&loaded.cls);
  }
}

auto LoadRunTimeClass(
    RuntimeEffects& runtime, const abi::ObjectDefinition* definition,
    const abi::RunTimeClassPattern* pattern, std::span<Scope* const> instances)
    -> const abi::RunTimeClass* {
  return AsRuntime(runtime).RunTimeClasses().Load(
      definition, pattern, instances);
}

void RegisterRunTimeClass(
    RuntimeEffects& runtime, const abi::RunTimeClass* cls) {
  AsRuntime(runtime).RunTimeClasses().Register(cls);
}

void InitializeRunTimeClass(
    RuntimeEffects& runtime, const abi::RunTimeClass* cls) {
  AsRuntime(runtime).RunTimeClasses().Initialize(cls);
}

void InitializeRunTimeClasses(RuntimeEffects& runtime) {
  AsRuntime(runtime).RunTimeClasses().InitializeAll();
}

void ActivateRunTimeClasses(RuntimeEffects& runtime) {
  AsRuntime(runtime).RunTimeClasses().ActivateAll();
}

auto NameBelowRunTimeClass(
    const abi::RunTimeClass* cls, const value::String& below) -> value::String {
  return value::String::FromLiteralText(
      std::format("{}{}", cls->name, below.View()));
}

auto RunTimeClassResolvedStatic(
    const abi::RunTimeClass* cls, std::int64_t position) noexcept -> void* {
  const abi::ResolvedStatic& named =
      cls->resolved_statics.Entries()[static_cast<std::size_t>(position)];
  if (named.run_time_class == nullptr) return named.cell;
  return MemberAt(
      RunTimeClassStatics(named.run_time_class),
      named.run_time_class->definition->static_property_offsets
          .Entries()[named.position]);
}

void InitializeResolvedStatic(
    RuntimeEffects& runtime, const abi::RunTimeClass* cls,
    std::int64_t position) {
  const abi::ResolvedStatic& named =
      cls->resolved_statics.Entries()[static_cast<std::size_t>(position)];
  if (named.run_time_class == nullptr) {
    named.initialize();
    return;
  }
  InitializeRunTimeClass(runtime, named.run_time_class);
}

void InitializeResolvedDefinition(
    RuntimeEffects& runtime, const abi::RunTimeClass* cls,
    std::int64_t position) {
  const abi::ResolvedDefinition& named = ResolvedDefinitionAt(cls, position);
  if (named.run_time_class == nullptr) return;
  InitializeRunTimeClass(runtime, named.run_time_class);
}

auto CreateObjectOfResolvedDefinition(
    const abi::RunTimeClass* cls, std::int64_t position) -> value::ObjectRef {
  const abi::ResolvedDefinition& named = ResolvedDefinitionAt(cls, position);
  value::ObjectRef created = CreateObjectOfClass(named.definition);
  if (named.run_time_class != nullptr) {
    RunTimeClassOf(ObjectRootOf(created)) = named.run_time_class;
  }
  return created;
}

auto DynamicCastToResolvedDefinition(
    const value::ObjectRef& ref, const abi::RunTimeClass* cls,
    std::int64_t position) -> value::ObjectRef {
  const abi::ResolvedDefinition& named = ResolvedDefinitionAt(cls, position);
  return named.run_time_class == nullptr
             ? DynamicCast(ref, named.definition)
             : DynamicCastToRunTimeClass(ref, named.run_time_class);
}

void LinkRunTimeClass(
    const abi::RunTimeClass* cls, const abi::RunTimeClass* base,
    std::span<const abi::RunTimeClass* const> local_interfaces) {
  if (cls->loaded == nullptr) {
    throw InternalError(
        "run-time class: a class the program states whole is linked -- please "
        "report this as a bug");
  }
  LoadedRunTimeClass& loaded = *cls->loaded;
  if (base != nullptr) {
    EnsureLinked(base);
    const auto supers = base->primary_supers.Entries();
    const auto interfaces = base->transitive_interfaces.Entries();
    loaded.primary_supers.assign(supers.begin(), supers.end());
    loaded.transitive_interfaces.assign(interfaces.begin(), interfaces.end());
  }
  loaded.primary_supers.push_back(cls);
  for (const abi::RunTimeClass* iface : local_interfaces) {
    EnsureLinked(iface);
    for (const abi::RunTimeClass* reached :
         iface->transitive_interfaces.Entries()) {
      AddOnce(loaded.transitive_interfaces, reached);
    }
    AddOnce(loaded.transitive_interfaces, iface);
  }
  loaded.cls.primary_supers = ViewOf(loaded.primary_supers);
  loaded.cls.transitive_interfaces = ViewOf(loaded.transitive_interfaces);
  loaded.state = LoadedRunTimeClass::State::kLinked;
}

void KeepRunTimeClassStatics(
    RuntimeEffects& runtime, const abi::RunTimeClass* cls,
    value::ObjectRef statics) {
  AsRuntime(runtime).RunTimeClasses().KeepStatics(cls, std::move(statics));
}

auto DynamicCastToRunTimeClass(
    const value::ObjectRef& ref, const abi::RunTimeClass* cls)
    -> value::ObjectRef {
  // Each one holds itself among its supers from when it is whole.
  const std::span<const abi::RunTimeClass* const> supers =
      cls->primary_supers.Entries();
  if (supers.empty()) {
    throw InternalError(
        "run-time class: a cast asks about a class the run has not linked "
        "-- please report this as a bug");
  }
  GcObject* object = ObjectRootOf(ref);
  if (object == nullptr) {
    return value::ObjectRef{};
  }
  if (object->definition == nullptr) {
    throw InternalError("run-time class: the value has no definition");
  }
  if (object->definition->run_time_class_offset == 0) {
    return value::ObjectRef{};
  }
  const abi::RunTimeClass* exact = RunTimeClassOf(object);
  const std::span<const abi::RunTimeClass* const> exact_supers =
      exact->primary_supers.Entries();
  const std::size_t depth = supers.size() - 1;
  const bool is_of =
      (depth < exact_supers.size() && exact_supers[depth] == cls) ||
      std::ranges::contains(exact->transitive_interfaces.Entries(), cls);
  return is_of ? ref : value::ObjectRef{};
}

}  // namespace lyra::runtime

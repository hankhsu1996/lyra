#pragma once

#include <cstddef>
#include <cstdint>
#include <deque>
#include <set>
#include <span>
#include <unordered_set>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/value/constant_span.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

class GcObject;
class RunTimeClassDictionary;
class RuntimeEffects;
class Scope;

// A run-time class the run loaded, with the entries its views are of and where
// what holds its static properties lies. It is loaded, then linked, as
// JVMS 5.3 and 5.4 take a class: loading makes it of its class and instances,
// and linking fills in what it holds of other run-time classes and then
// prepares it, making its static properties at the value each type starts with.
// One of a specialization is linked from `pattern`, which the program states,
// and may load others into the `dictionary` holding it; one of a class an
// instance declares has no pattern, and its definition links it.
struct LoadedRunTimeClass {
  enum class State : std::uint8_t { kLoaded, kLinked };

  abi::RunTimeClass cls;
  RunTimeClassDictionary* dictionary = nullptr;
  const abi::RunTimeClassPattern* pattern = nullptr;
  std::vector<Scope*> instances;
  std::vector<const abi::RunTimeClass*> primary_supers;
  std::vector<const abi::RunTimeClass*> transitive_interfaces;
  std::vector<const abi::RunTimeClass*> resolved_classes;
  std::vector<abi::ResolvedDefinition> resolved_definitions;
  std::vector<abi::ResolvedMethod> resolved_methods;
  std::vector<abi::ResolvedStatic> resolved_statics;
  GcObject* statics = nullptr;
  State state = State::kLoaded;
};

// The run-time classes of one run, as a JVM's dictionary holds those a loader
// defined: those the program states, which the design's root registers, and
// those the run loads. Each scope loads those its bodies name, and those of the
// classes it declares, as it resolves; once every scope has, each is linked,
// which may load more. Their static properties are given the values their
// declarations assign as the design's root initializes, once every namespace
// has and before any instance of the design does, so before any procedure
// starts (LRM 10.5), and what their code samples starts being kept as the
// design activates.
class RunTimeClassDictionary {
 public:
  // Takes `cls`, which the program states whole, among those of the run, and
  // makes its static properties, each at the value its type starts with.
  void Register(const abi::RunTimeClass* cls);

  // The run-time class of the class `definition` defines, as the
  // specialization stating `pattern` has it and none where an instance declares
  // the class, applied to `instances`: the one already loaded, or a new one.
  auto Load(
      const abi::ObjectDefinition* definition,
      const abi::RunTimeClassPattern* pattern,
      std::span<Scope* const> instances) -> const abi::RunTimeClass*;

  // Has `cls` hold its static properties in the object `statics` names, which
  // lives as long as the run does.
  void KeepStatics(const abi::RunTimeClass* cls, value::ObjectRef statics);

  // Links every run-time class loaded so far, and each one linking them loads.
  void Link();

  // Gives the static properties of `cls` the values their declarations assign,
  // once however often it is asked, after those of each class it extends. The
  // body doing so first asks for each run-time class the assignments use, as a
  // namespace's does for each namespace they read; a request one's own
  // initialization makes of it is answered at once, as JLS 12.4.2 answers a
  // recursive one.
  void Initialize(const abi::RunTimeClass* cls);

  // Does so for every one of the run.
  void InitializeAll();

  // Has every one of the run start keeping what its class's code samples (LRM
  // 16.5.1, 16.9.3), once every initializer of the design has run.
  void ActivateAll();

 private:
  // Those the program states and then those the run loaded, each in the order
  // the run took it.
  void ForEach(const auto& visit) const;

  // Orders run-time classes by their definition, their pattern -- which tells
  // apart the specializations one definition serves -- and then their
  // instances, and finds one by those before it is made.
  struct ByIdentity {
    using is_transparent = void;

    struct Identity {
      const abi::ObjectDefinition* definition;
      const abi::RunTimeClassPattern* pattern;
      std::span<Scope* const> instances;
    };

    static auto Of(const abi::RunTimeClass* cls) -> Identity {
      return {
          .definition = cls->definition,
          .pattern = cls->loaded->pattern,
          .instances = cls->instances.Entries()};
    }
    static auto Of(const Identity& identity) -> Identity {
      return identity;
    }

    auto operator()(const auto& a, const auto& b) const -> bool;
  };

  std::vector<const abi::RunTimeClass*> stated_;
  std::set<const abi::RunTimeClass*, ByIdentity> loaded_by_identity_;
  std::deque<LoadedRunTimeClass> loaded_;
  // Those whose initialization has begun, loaded by the run or stated by the
  // program. Held for the run rather than in what the program states, so a
  // second design brought up in one process starts with none of them begun.
  std::unordered_set<const abi::RunTimeClass*> initialized_;
  // What holds the static properties of each, owned here so that reading one
  // off its run-time class is reading an address.
  std::vector<value::ObjectRef> statics_;
  bool linked_ = false;
};

// The run-time class of the class `definition` defines applied to
// `instances`, loaded where the run has none yet: as the specialization stating
// `pattern` has it, which is null for a class an instance declares.
auto LoadRunTimeClass(
    RuntimeEffects& runtime, const abi::ObjectDefinition* definition,
    const abi::RunTimeClassPattern* pattern, std::span<Scope* const> instances)
    -> const abi::RunTimeClass*;

// Takes `cls`, which the program states, among the run-time classes of the run,
// and makes its static properties, before anything reads one.
void RegisterRunTimeClass(
    RuntimeEffects& runtime, const abi::RunTimeClass* cls);

// Gives the static properties of `cls`, or of every run-time class of the run,
// the values their declarations assign, where nothing has yet.
void InitializeRunTimeClass(
    RuntimeEffects& runtime, const abi::RunTimeClass* cls);
void InitializeRunTimeClasses(RuntimeEffects& runtime);

// Has every run-time class of the run start keeping what its class's code
// samples.
void ActivateRunTimeClasses(RuntimeEffects& runtime);

// The hierarchical name of a scope of the class (LRM 21.2.1.5): the name of
// `cls` followed by `below`, which begins with the separator joining the two.
auto NameBelowRunTimeClass(
    const abi::RunTimeClass* cls, const value::String& below) -> value::String;

// What `cls` holds, each read off it and raising nothing, so a body reads them
// on its way out as well: the instance at `position` among those it is applied
// to; the run-time class at `position` among those its bodies name; the code of
// the method at `position` among those its specialization resolves for them,
// and the run-time class that method is entered with, null where it is entered
// with none; the cell of the static property at `position` among those resolved
// so, and the value at `position` among those they read of it; the run-time
// class of the class of its lineage at `depth`; and the object holding its
// static properties. Each position and depth is one the code of a class of the
// lineage counted, so it is one the class has. A call of a method shared by
// specializations reads some of these before entering it, so each is a read
// where it is written and never a call.
inline auto RunTimeClassInstance(
    const abi::RunTimeClass* cls, std::int64_t position) noexcept -> Scope* {
  return cls->instances.Entries()[static_cast<std::size_t>(position)];
}
inline auto RunTimeClassResolvedClass(
    const abi::RunTimeClass* cls, std::int64_t position) noexcept
    -> const abi::RunTimeClass* {
  return cls->resolved_classes.Entries()[static_cast<std::size_t>(position)];
}
inline auto RunTimeClassResolvedMethod(
    const abi::RunTimeClass* cls, std::int64_t position) noexcept
    -> abi::ErasedEntry {
  return cls->resolved_methods.Entries()[static_cast<std::size_t>(position)]
      .code;
}
inline auto RunTimeClassOfResolvedMethod(
    const abi::RunTimeClass* cls, std::int64_t position) noexcept
    -> const abi::RunTimeClass* {
  return cls->resolved_methods.Entries()[static_cast<std::size_t>(position)]
      .run_time_class;
}
inline auto RunTimeClassResolvedValue(
    const abi::RunTimeClass* cls, std::int64_t position) noexcept -> const
    void* {
  return cls->resolved_values.Entries()[static_cast<std::size_t>(position)];
}
inline auto RunTimeClassPrimarySuper(
    const abi::RunTimeClass* cls, std::int64_t depth) noexcept
    -> const abi::RunTimeClass* {
  return cls->primary_supers.Entries()[static_cast<std::size_t>(depth)];
}
inline auto RunTimeClassStatics(const abi::RunTimeClass* cls) noexcept
    -> GcObject* {
  return *cls->statics;
}
auto RunTimeClassResolvedStatic(
    const abi::RunTimeClass* cls, std::int64_t position) noexcept -> void*;

// Gives what declares that static property -- its class's run-time class, or
// the namespace holding a class with none -- the values its declarations
// assign, where nothing has yet, for an initializer about to read the property;
// and does so for the run-time class of the class at `position` among those the
// bodies of `cls` create an object of, where it has one, for an initializer
// about to create one.
void InitializeResolvedStatic(
    RuntimeEffects& runtime, const abi::RunTimeClass* cls,
    std::int64_t position);
void InitializeResolvedDefinition(
    RuntimeEffects& runtime, const abi::RunTimeClass* cls,
    std::int64_t position);

// A handle to a new object of the class at `position` among those the bodies of
// `cls` create an object of or cast to, holding the run-time class it is made
// of where its class has any, and with no constructor run (LRM 8.7, 8.25); and
// `ref` where the object it names is a value of that class, and otherwise a
// handle naming nothing (LRM 8.16).
[[nodiscard]] auto CreateObjectOfResolvedDefinition(
    const abi::RunTimeClass* cls, std::int64_t position) -> value::ObjectRef;
[[nodiscard]] auto DynamicCastToResolvedDefinition(
    const value::ObjectRef& ref, const abi::RunTimeClass* cls,
    std::int64_t position) -> value::ObjectRef;

// Links `cls`, which the run loaded, with what it extends -- none where that
// has no run-time class -- and the interface classes its declaration names.
// Those are linked first, since what `cls` holds of its supertypes is made from
// what they hold of theirs.
void LinkRunTimeClass(
    const abi::RunTimeClass* cls, const abi::RunTimeClass* base,
    std::span<const abi::RunTimeClass* const> local_interfaces);

// Has `cls` hold its static properties in the object `statics` names (LRM 8.9),
// which the run keeps from then on.
void KeepRunTimeClassStatics(
    RuntimeEffects& runtime, const abi::RunTimeClass* cls,
    value::ObjectRef statics);

// `ref` where the object it names is a value of `cls` (LRM 8.16) -- of it, of
// a class extending it, or of one implementing it where it is an interface
// class, directly or through what the interface classes named extend (LRM
// 8.26.6.3) -- and a handle naming nothing otherwise.
[[nodiscard]] auto DynamicCastToRunTimeClass(
    const value::ObjectRef& ref, const abi::RunTimeClass* cls)
    -> value::ObjectRef;

}  // namespace lyra::runtime

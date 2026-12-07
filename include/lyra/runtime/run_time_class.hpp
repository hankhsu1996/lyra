#pragma once

#include <cstdint>
#include <deque>
#include <set>
#include <span>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/value/object_ref.hpp"

namespace lyra::runtime {

class GcObject;
class RuntimeEffects;
class Scope;

// A class that is a type of instances of the design hierarchy as the run has
// it: the class's definition applied to the instances its parts belong to
// (LRM 6.22, 8.25), as a JVM's run-time class is a class file applied to the
// loader defining it. The definition is the code every such type shares; this
// is the type an object is of, what its static properties are kept in (LRM
// 8.9), and what a cast toward the type compares (LRM 8.16). Two are one type
// exactly where their definition and their instances are, so the run loads
// each once.
//
// `instances` is first the one declaring the class, where an instance does,
// then those its parameters' types belong to, each once, in the order the
// class's declaration first reaches them. What the run knows of its supertypes
// is held once for every object of it, as a JVM's run-time class holds them:
// `primary_supers` is the run-time class of each class of its lineage that is
// a type of instances, from the first such down to this one, so the code of a
// class at depth d finds its own at position d, and a cast toward a class
// compares one entry; `transitive_interfaces` is every interface class it is
// of, each once however many ways it is reached (LRM 8.26.6.3). The run-time
// class of each class its bodies name is in `resolved_classes`, at the
// position those bodies read it at.
//
// A run-time class is loaded, then linked, then initialized, as JVMS 5.3 to
// 5.5 take a class: loading makes it of its definition and instances, linking
// fills in what it holds of other run-time classes and makes its static
// properties at the value each type starts with, and initializing gives them
// the values their declarations assign.
struct RunTimeClass {
  enum class State : std::uint8_t {
    kLoaded,
    kLinked,
    kBeingInitialized,
    kInitialized
  };

  const abi::ObjectDefinition* definition = nullptr;
  std::vector<Scope*> instances;
  std::vector<RunTimeClass*> primary_supers;
  std::vector<RunTimeClass*> transitive_interfaces;
  std::vector<RunTimeClass*> resolved_classes;
  value::ObjectRef statics;
  State state = State::kLoaded;
};

// The run-time classes one run has loaded, as a JVM's dictionary holds those
// a loader defined. Each scope loads those its bodies name, and those of the
// classes it declares, as it resolves; once every scope has, each is linked by
// its class's definition, which may load more. Their static properties are
// given the values their declarations assign as the design's root
// initializes, once every namespace has and before any instance of the design
// does, so before any procedure starts (LRM 10.5).
class RunTimeClassDictionary {
 public:
  auto Load(
      const abi::ObjectDefinition* definition,
      std::span<Scope* const> instances) -> RunTimeClass*;

  // Links every run-time class loaded so far, and each one linking them loads.
  void Link();

  // Gives each one's static properties the values their declarations assign,
  // each after those of the classes it extends and of the classes its bodies
  // name, as a namespace's run after those of the namespaces it reads; where
  // two name each other, the one the run loaded first goes after the other.
  void Initialize();

 private:
  // Orders run-time classes by their definition and then their instances,
  // and finds one by those two before it is made.
  struct ByIdentity {
    using is_transparent = void;

    struct Identity {
      const abi::ObjectDefinition* definition;
      std::span<Scope* const> instances;
    };

    static auto Of(const RunTimeClass* cls) -> Identity {
      return {.definition = cls->definition, .instances = cls->instances};
    }
    static auto Of(const Identity& identity) -> Identity {
      return identity;
    }

    auto operator()(const auto& a, const auto& b) const -> bool;
  };

  std::set<RunTimeClass*, ByIdentity> loaded_by_identity_;
  std::deque<RunTimeClass> loaded_;
  bool linked_ = false;
};

// The run-time class of the class `definition` defines applied to
// `instances`, loaded where the run has none yet.
auto LoadRunTimeClass(
    RuntimeEffects& runtime, const abi::ObjectDefinition* definition,
    std::span<Scope* const> instances) -> RunTimeClass*;

// Gives the static properties of every run-time class the run loaded the
// values their declarations assign.
void InitializeRunTimeClasses(RuntimeEffects& runtime);

// What `cls` holds, each read off it and raising nothing, so a body reads them
// on its way out as well: the instance at `position` among those it is applied
// to; the run-time class at `position` among those its bodies name; the
// run-time class of the class of its lineage at `depth`; and the object
// holding its static properties. Each position and depth is one the code of a
// class of the lineage counted, so it is one the class has.
auto RunTimeClassInstance(
    const RunTimeClass* cls, std::int64_t position) noexcept -> Scope*;
auto RunTimeClassResolvedClass(
    const RunTimeClass* cls, std::int64_t position) noexcept -> RunTimeClass*;
auto RunTimeClassPrimarySuper(
    const RunTimeClass* cls, std::int64_t depth) noexcept -> RunTimeClass*;
auto RunTimeClassStatics(const RunTimeClass* cls) noexcept -> GcObject*;

// Links `cls` with what it extends -- none where that is a type of no
// instance -- the interface classes its declaration names, the run-time
// classes its bodies name, and the object holding its static properties. What
// it extends and the interface classes are linked first, since what `cls`
// holds of its supertypes is made from what they hold of theirs.
void LinkRunTimeClass(
    RunTimeClass* cls, RunTimeClass* base,
    std::span<RunTimeClass* const> local_interfaces,
    std::span<RunTimeClass* const> resolved_classes, value::ObjectRef statics);

// `ref` where the object it names is a value of `cls` (LRM 8.16) -- of it, of
// a class extending it, or of one implementing it where it is an interface
// class, directly or through what the interface classes named extend (LRM
// 8.26.6.3) -- and a handle naming nothing otherwise.
[[nodiscard]] auto DynamicCastToRunTimeClass(
    const value::ObjectRef& ref, const RunTimeClass* cls) -> value::ObjectRef;

}  // namespace lyra::runtime

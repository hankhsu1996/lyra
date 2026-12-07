#include "lyra/runtime/run_time_class.hpp"

#include <array>
#include <gtest/gtest.h>
#include <map>
#include <memory>
#include <tuple>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/value/object_ref.hpp"

namespace {

using lyra::InternalError;
using lyra::abi::ObjectDefinition;
using lyra::runtime::AdoptObject;
using lyra::runtime::DynamicCastToRunTimeClass;
using lyra::runtime::EndObjectOf;
using lyra::runtime::GcObject;
using lyra::runtime::LinkRunTimeClass;
using lyra::runtime::ObjectRootOf;
using lyra::runtime::RunTimeClass;
using lyra::runtime::RunTimeClassDictionary;
using lyra::runtime::RunTimeClassPrimarySuper;
using lyra::runtime::Scope;
using lyra::value::ObjectRef;

// Three instances of the design hierarchy, which the run-time classes below
// are applied to and never enter.
auto InstanceA() -> Scope* {
  static Scope instance;
  return &instance;
}
auto InstanceB() -> Scope* {
  static Scope instance;
  return &instance;
}
auto InstanceC() -> Scope* {
  static Scope instance;
  return &instance;
}

// The dictionary of the run a test stands for, which each definition's link
// loads the run-time classes it names in.
auto Loading() -> RunTimeClassDictionary*& {
  static RunTimeClassDictionary* loading = nullptr;
  return loading;
}

auto Loaded(const ObjectDefinition* definition, Scope* applied_to)
    -> RunTimeClass* {
  const std::array<Scope*, 1> instances{applied_to};
  return Loading()->Load(definition, instances);
}

constexpr auto InterfaceClass(void (*link)(RunTimeClass*)) -> ObjectDefinition {
  return ObjectDefinition{
      .base = nullptr,
      .scope = nullptr,
      .class_object = nullptr,
      .end = nullptr,
      .interfaces = {},
      .methods = nullptr,
      .run_time_class = nullptr,
      .link = link,
      .initialize = nullptr};
}

// Interface classes of instances: `Root` and `Leaf` extending nothing, and
// `Left` and `Right` each extending `Root` applied to C, as a parameter naming
// a type of C would make it, whatever they are applied to themselves.
void LinkAlone(RunTimeClass* cls) {
  LinkRunTimeClass(cls, nullptr, {}, {}, ObjectRef{});
}
constexpr ObjectDefinition kRootIface = InterfaceClass(&LinkAlone);
constexpr ObjectDefinition kLeafIface = InterfaceClass(&LinkAlone);
void LinkExtendingRoot(RunTimeClass* cls) {
  LinkRunTimeClass(
      cls, nullptr, std::array{Loaded(&kRootIface, InstanceC())}, {},
      ObjectRef{});
}
constexpr ObjectDefinition kLeftIface = InterfaceClass(&LinkExtendingRoot);
constexpr ObjectDefinition kRightIface = InterfaceClass(&LinkExtendingRoot);

// A class implementing `Leaf` applied to A and to B, `Left` applied to A and
// `Right` applied to B -- so `Root` applied to C along two paths -- whose
// objects keep the run-time class they are of, here beside each object rather
// than in it.
auto Kept() -> std::map<const GcObject*, RunTimeClass*>& {
  static std::map<const GcObject*, RunTimeClass*> kept;
  return kept;
}
auto KeptRunTimeClass(GcObject* object) -> RunTimeClass* {
  return Kept().at(object);
}
void LinkImplementing(RunTimeClass* cls) {
  LinkRunTimeClass(
      cls, nullptr,
      std::array{
          Loaded(&kLeafIface, InstanceA()), Loaded(&kLeafIface, InstanceB()),
          Loaded(&kLeftIface, InstanceA()), Loaded(&kRightIface, InstanceB())},
      {}, ObjectRef{});
}
const ObjectDefinition kImplementing{
    .base = nullptr,
    .scope = nullptr,
    .class_object = nullptr,
    .end = &EndObjectOf<GcObject>,
    .interfaces = {},
    .methods = nullptr,
    .run_time_class = &KeptRunTimeClass,
    .link = &LinkImplementing,
    .initialize = nullptr};

// A class extending it, whose run-time class applied to B extends the one
// applied to A, as a base named through a port bound elsewhere would.
void LinkExtending(RunTimeClass* cls) {
  LinkRunTimeClass(
      cls, Loaded(&kImplementing, InstanceA()), {}, {}, ObjectRef{});
}
const ObjectDefinition kExtending{
    .base = &kImplementing,
    .scope = nullptr,
    .class_object = nullptr,
    .end = &EndObjectOf<GcObject>,
    .interfaces = {},
    .methods = nullptr,
    .run_time_class = &KeptRunTimeClass,
    .link = &LinkExtending,
    .initialize = nullptr};

auto ObjectOf(RunTimeClass* cls) -> ObjectRef {
  auto built = std::make_unique<GcObject>();
  built->definition = cls->definition;
  Kept()[built.get()] = cls;
  return AdoptObject(built.release());
}

// Whether a cast of `ref` toward `cls` keeps the object, as `$cast` asks.
auto IsOf(const ObjectRef& ref, const RunTimeClass* cls) -> bool {
  GcObject* cast = ObjectRootOf(DynamicCastToRunTimeClass(ref, cls));
  return cast != nullptr && cast == ObjectRootOf(ref);
}

// A class is one type per tuple of instances it is applied to (LRM 6.22,
// 8.25), loaded once whoever names it; an object is a value of its own type,
// of each type that one extends, and of each interface class any of them
// names, directly or through what those extend, however many paths reach one
// (LRM 8.16, 8.26.6.3). It is a value of no type applied to other instances,
// and a handle naming no object is of none. The code of each class of a
// lineage finds its own type at its depth in the one an object is of. Nothing
// is loaded once the run has linked, and nothing is cast toward before.
TEST(RunTimeClassTest, AnObjectIsOfTheTypesItsRunTimeClassHolds) {
  RunTimeClassDictionary run;
  Loading() = &run;
  RunTimeClass* implementing_a = Loaded(&kImplementing, InstanceA());
  RunTimeClass* implementing_b = Loaded(&kImplementing, InstanceB());
  RunTimeClass* root_a = Loaded(&kRootIface, InstanceA());
  RunTimeClass* left_b = Loaded(&kLeftIface, InstanceB());
  RunTimeClass* extending_b = Loaded(&kExtending, InstanceB());
  EXPECT_EQ(Loaded(&kImplementing, InstanceA()), implementing_a);
  EXPECT_NE(implementing_a, implementing_b);
  EXPECT_THROW(
      std::ignore = DynamicCastToRunTimeClass(ObjectRef{}, implementing_a),
      InternalError);
  run.Link();
  EXPECT_THROW(
      std::ignore = Loaded(&kImplementing, InstanceC()), InternalError);

  const ObjectRef object = ObjectOf(implementing_a);
  EXPECT_TRUE(IsOf(object, implementing_a));
  EXPECT_FALSE(IsOf(object, implementing_b));
  EXPECT_TRUE(IsOf(object, Loaded(&kLeafIface, InstanceA())));
  EXPECT_TRUE(IsOf(object, Loaded(&kLeafIface, InstanceB())));
  EXPECT_TRUE(IsOf(object, Loaded(&kLeftIface, InstanceA())));
  EXPECT_FALSE(IsOf(object, left_b));
  EXPECT_TRUE(IsOf(object, Loaded(&kRightIface, InstanceB())));
  EXPECT_TRUE(IsOf(object, Loaded(&kRootIface, InstanceC())));
  EXPECT_FALSE(IsOf(object, root_a));
  EXPECT_FALSE(IsOf(object, extending_b));

  const ObjectRef extending = ObjectOf(extending_b);
  EXPECT_TRUE(IsOf(extending, extending_b));
  EXPECT_TRUE(IsOf(extending, implementing_a));
  EXPECT_FALSE(IsOf(extending, implementing_b));
  EXPECT_TRUE(IsOf(extending, Loaded(&kRootIface, InstanceC())));
  EXPECT_FALSE(IsOf(ObjectRef{}, implementing_a));

  EXPECT_EQ(RunTimeClassPrimarySuper(extending_b, 0), implementing_a);
  EXPECT_EQ(RunTimeClassPrimarySuper(extending_b, 1), extending_b);
  EXPECT_EQ(RunTimeClassPrimarySuper(implementing_b, 0), implementing_b);
}

// The classes whose static properties have been given their declared values,
// in the order they were.
auto InitializedSoFar() -> std::vector<const ObjectDefinition*>& {
  static std::vector<const ObjectDefinition*> order;
  return order;
}
void RecordInitialized(RunTimeClass* cls) {
  InitializedSoFar().push_back(cls->definition);
}

constexpr auto InitializedClass(
    const ObjectDefinition* base, void (*link)(RunTimeClass*))
    -> ObjectDefinition {
  return ObjectDefinition{
      .base = base,
      .scope = nullptr,
      .class_object = nullptr,
      .end = &EndObjectOf<GcObject>,
      .interfaces = {},
      .methods = nullptr,
      .run_time_class = &KeptRunTimeClass,
      .link = link,
      .initialize = &RecordInitialized};
}

// `Base`; `Read`, whose bodies name `Derived` back; and `Derived`, extending
// `Base` and naming `Read`, each applied to the instance it is loaded for.
void LinkRead(RunTimeClass* cls);
void LinkDerived(RunTimeClass* cls);
constexpr ObjectDefinition kBase = InitializedClass(nullptr, &LinkAlone);
constexpr ObjectDefinition kRead = InitializedClass(nullptr, &LinkRead);
constexpr ObjectDefinition kDerived = InitializedClass(&kBase, &LinkDerived);
void LinkRead(RunTimeClass* cls) {
  LinkRunTimeClass(
      cls, nullptr, {}, std::array{Loaded(&kDerived, cls->instances.front())},
      ObjectRef{});
}
void LinkDerived(RunTimeClass* cls) {
  Scope* instance = cls->instances.front();
  LinkRunTimeClass(
      cls, Loaded(&kBase, instance), {}, std::array{Loaded(&kRead, instance)},
      ObjectRef{});
}

// A run-time class's static properties are given their declared values after
// those of each class it extends and of each class its bodies name, whatever
// order the run loaded them in, so an initializer reading either reads the
// value written for it (LRM 10.5); a class its own initialization reaches
// again is not waited for, and goes after it. Nothing is initialized before
// the run has linked it.
TEST(RunTimeClassTest, AClassIsInitializedAfterTheClassesItReads) {
  RunTimeClassDictionary unlinked;
  Loading() = &unlinked;
  std::ignore = Loaded(&kBase, InstanceA());
  EXPECT_THROW(unlinked.Initialize(), InternalError);

  RunTimeClassDictionary run;
  Loading() = &run;
  std::ignore = Loaded(&kDerived, InstanceA());
  run.Link();
  InitializedSoFar().clear();
  run.Initialize();
  EXPECT_EQ(
      InitializedSoFar(),
      (std::vector<const ObjectDefinition*>{&kBase, &kRead, &kDerived}));
}

}  // namespace

#include "lyra/runtime/run_time_class.hpp"

#include <array>
#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <iterator>
#include <memory>
#include <tuple>
#include <utility>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/value/constant_span.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/string.hpp"

namespace {

using lyra::InternalError;
using lyra::abi::ObjectDefinition;
using lyra::abi::ResolvedDefinition;
using lyra::abi::ResolvedMethod;
using lyra::abi::ResolvedStatic;
using lyra::abi::RunTimeClass;
using lyra::abi::RunTimeClassPattern;
using lyra::abi::RunTimeClassReference;
using lyra::runtime::AdoptObject;
using lyra::runtime::CreateObjectOf;
using lyra::runtime::CreateObjectOfResolvedDefinition;
using lyra::runtime::DynamicCastToResolvedDefinition;
using lyra::runtime::DynamicCastToRunTimeClass;
using lyra::runtime::EndObjectOf;
using lyra::runtime::GcObject;
using lyra::runtime::InitializeResolvedDefinition;
using lyra::runtime::InitializeResolvedStatic;
using lyra::runtime::KeepRunTimeClassStatics;
using lyra::runtime::LinkRunTimeClass;
using lyra::runtime::NameBelowRunTimeClass;
using lyra::runtime::ObjectRootOf;
using lyra::runtime::Runtime;
using lyra::runtime::RunTimeClassDictionary;
using lyra::runtime::RunTimeClassOfResolvedMethod;
using lyra::runtime::RunTimeClassPrimarySuper;
using lyra::runtime::RunTimeClassResolvedClass;
using lyra::runtime::RunTimeClassResolvedMethod;
using lyra::runtime::RunTimeClassResolvedStatic;
using lyra::runtime::RunTimeClassResolvedValue;
using lyra::runtime::RunTimeClassStatics;
using lyra::runtime::Scope;
using lyra::value::ConstantSpan;
using lyra::value::ObjectRef;
using lyra::value::String;

// Three instances of the design hierarchy, which the run-time classes below
// are applied to and never enter, each built in a run, as every instance is.
auto BuiltInstance() -> std::unique_ptr<Scope> {
  const Runtime building;
  return std::make_unique<Scope>();
}
auto InstanceA() -> Scope* {
  static const std::unique_ptr<Scope> kInstance = BuiltInstance();
  return kInstance.get();
}
auto InstanceB() -> Scope* {
  static const std::unique_ptr<Scope> kInstance = BuiltInstance();
  return kInstance.get();
}
auto InstanceC() -> Scope* {
  static const std::unique_ptr<Scope> kInstance = BuiltInstance();
  return kInstance.get();
}

// The dictionary of the run a test stands for, which each definition's link
// loads the run-time classes it names in.
auto Loading() -> RunTimeClassDictionary*& {
  static RunTimeClassDictionary* loading = nullptr;
  return loading;
}

auto Loaded(const ObjectDefinition* definition, Scope* applied_to)
    -> const RunTimeClass* {
  const std::array<Scope*, 1> instances{applied_to};
  return Loading()->Load(definition, nullptr, instances);
}

constexpr auto InterfaceClass(void (*link)(const RunTimeClass*))
    -> ObjectDefinition {
  return ObjectDefinition{
      .base = nullptr,
      .scope = nullptr,
      .class_object = nullptr,
      .create = nullptr,
      .end = nullptr,
      .interfaces = {},
      .methods = nullptr,
      .summaries = {},
      .run_time_class_offset = 0,
      .static_property_offsets = {},
      .link = link,
      .prepare = nullptr,
      .initialize = nullptr,
      .activate = nullptr};
}

// Interface classes of instances: `Root` and `Leaf` extending nothing, and
// `Left` and `Right` each extending `Root` applied to C, as a parameter naming
// a type of C would make it, whatever they are applied to themselves.
void LinkAlone(const RunTimeClass* cls) {
  LinkRunTimeClass(cls, nullptr, {});
}
constexpr ObjectDefinition kRootIface = InterfaceClass(&LinkAlone);
constexpr ObjectDefinition kLeafIface = InterfaceClass(&LinkAlone);
void LinkExtendingRoot(const RunTimeClass* cls) {
  LinkRunTimeClass(cls, nullptr, std::array{Loaded(&kRootIface, InstanceC())});
}
constexpr ObjectDefinition kLeftIface = InterfaceClass(&LinkExtendingRoot);
constexpr ObjectDefinition kRightIface = InterfaceClass(&LinkExtendingRoot);

// An object of a class that has run-time classes, which keeps the one it was
// made of; and one a run-time class holds two static properties in.
class Recording : public GcObject {
 public:
  const RunTimeClass* made_of = nullptr;
};
class Statics : public GcObject {
 public:
  int first = 0;
  int second = 0;
};

// How many bytes into a `T` its member `member` lies, as a unit laying the
// class out states it.
auto BytesBetween(const void* from, const void* to) noexcept -> std::size_t {
  return static_cast<std::size_t>(std::distance(
      static_cast<const std::byte*>(from), static_cast<const std::byte*>(to)));
}
template <typename T, typename Member>
auto OffsetOf(Member T::* member) noexcept -> std::size_t {
  static const T kObject;
  return BytesBetween(
      static_cast<const GcObject*>(&kObject),
      static_cast<const void*>(&(kObject.*member)));
}

// A class implementing `Leaf` applied to A and to B, `Left` applied to A and
// `Right` applied to B -- so `Root` applied to C along two paths.
void LinkImplementing(const RunTimeClass* cls) {
  LinkRunTimeClass(
      cls, nullptr,
      std::array{
          Loaded(&kLeafIface, InstanceA()), Loaded(&kLeafIface, InstanceB()),
          Loaded(&kLeftIface, InstanceA()), Loaded(&kRightIface, InstanceB())});
}
const ObjectDefinition kImplementing{
    .base = nullptr,
    .scope = nullptr,
    .class_object = nullptr,
    .create = &CreateObjectOf<Recording>,
    .end = &EndObjectOf<Recording>,
    .interfaces = {},
    .methods = nullptr,
    .summaries = {},
    .run_time_class_offset = OffsetOf(&Recording::made_of),
    .static_property_offsets = {},
    .link = &LinkImplementing,
    .prepare = nullptr,
    .initialize = nullptr,
    .activate = nullptr};

// A class extending it, whose run-time class applied to B extends the one
// applied to A, as a base named through a port bound elsewhere would.
void LinkExtending(const RunTimeClass* cls) {
  LinkRunTimeClass(cls, Loaded(&kImplementing, InstanceA()), {});
}
const ObjectDefinition kExtending{
    .base = &kImplementing,
    .scope = nullptr,
    .class_object = nullptr,
    .create = &CreateObjectOf<Recording>,
    .end = &EndObjectOf<Recording>,
    .interfaces = {},
    .methods = nullptr,
    .summaries = {},
    .run_time_class_offset = OffsetOf(&Recording::made_of),
    .static_property_offsets = {},
    .link = &LinkExtending,
    .prepare = nullptr,
    .initialize = nullptr,
    .activate = nullptr};

auto ObjectOf(const RunTimeClass* cls) -> ObjectRef {
  auto built = std::make_unique<Recording>();
  built->definition = cls->definition;
  built->made_of = cls;
  return AdoptObject(built.release());
}

// The object a run-time class holds its static properties in, of a class with
// no run-time class of its own.
const ObjectDefinition kStatics{
    .base = nullptr,
    .scope = nullptr,
    .class_object = nullptr,
    .create = &CreateObjectOf<Statics>,
    .end = &EndObjectOf<Statics>,
    .interfaces = {},
    .methods = nullptr,
    .summaries = {},
    .run_time_class_offset = 0,
    .static_property_offsets = {},
    .link = nullptr,
    .prepare = nullptr,
    .initialize = nullptr,
    .activate = nullptr};
auto NewStatics() -> std::unique_ptr<Statics> {
  auto built = std::make_unique<Statics>();
  built->definition = &kStatics;
  return built;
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
  const RunTimeClass* implementing_a = Loaded(&kImplementing, InstanceA());
  const RunTimeClass* implementing_b = Loaded(&kImplementing, InstanceB());
  const RunTimeClass* root_a = Loaded(&kRootIface, InstanceA());
  const RunTimeClass* left_b = Loaded(&kLeftIface, InstanceB());
  const RunTimeClass* extending_b = Loaded(&kExtending, InstanceB());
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

// The classes whose static properties have been made, in the order they were,
// each found linked, since a class is prepared only then.
auto PreparedSoFar() -> std::vector<const ObjectDefinition*>& {
  static std::vector<const ObjectDefinition*> order;
  return order;
}
void RecordPrepared(const RunTimeClass* cls) {
  EXPECT_FALSE(cls->primary_supers.Entries().empty());
  PreparedSoFar().push_back(cls->definition);
}

// The classes whose static properties have been given their declared values,
// in the order they were.
auto InitializedSoFar() -> std::vector<const ObjectDefinition*>& {
  static std::vector<const ObjectDefinition*> order;
  return order;
}
void RecordInitialized(const RunTimeClass* cls) {
  InitializedSoFar().push_back(cls->definition);
}

// The run-time classes that have started keeping what their code samples, in
// the order they did.
auto ActivatedSoFar() -> std::vector<const RunTimeClass*>& {
  static std::vector<const RunTimeClass*> order;
  return order;
}
void RecordActivated(const RunTimeClass* cls) {
  ActivatedSoFar().push_back(cls);
}

// How far into a `Statics` each of its two properties lies, in reverse, so a
// position is told apart from an offset.
const std::array<std::size_t, 2> kOffsetsInStatics{
    OffsetOf(&Statics::second), OffsetOf(&Statics::first)};

auto InitializedClass(
    const ObjectDefinition* base, void (*link)(const RunTimeClass*),
    void (*initialize)(const RunTimeClass*) = &RecordInitialized) noexcept
    -> ObjectDefinition {
  return ObjectDefinition{
      .base = base,
      .scope = nullptr,
      .class_object = nullptr,
      .create = &CreateObjectOf<Recording>,
      .end = &EndObjectOf<Recording>,
      .interfaces = {},
      .methods = nullptr,
      .summaries = {},
      .run_time_class_offset = OffsetOf(&Recording::made_of),
      .static_property_offsets = ConstantSpan<std::size_t>(&kOffsetsInStatics),
      .link = link,
      .prepare = &RecordPrepared,
      .initialize = initialize,
      .activate = &RecordActivated};
}

// `Base`, which an instance declares; and two specializations a namespace
// holds, `Read`, whose bodies name `Derived` back, and `Derived`, extending
// `Base` and naming `Read`, each applied to the instance it is loaded for. An
// initializer of each of the last two uses the class it names.
void InitializeReader(const RunTimeClass* cls) {
  Loading()->Initialize(RunTimeClassResolvedClass(cls, 0));
  RecordInitialized(cls);
}
const ObjectDefinition kBase = InitializedClass(nullptr, &LinkAlone);
const ObjectDefinition kRead =
    InitializedClass(nullptr, nullptr, &InitializeReader);
const ObjectDefinition kDerived =
    InitializedClass(&kBase, nullptr, &InitializeReader);
extern const RunTimeClassPattern kReadPattern;
extern const RunTimeClassPattern kDerivedPattern;
constexpr std::array<std::int32_t, 1> kFirstInstance{0};
constexpr std::array<RunTimeClassReference, 1> kReadNames{RunTimeClassReference{
    .stated = nullptr,
    .definition = &kDerived,
    .pattern = &kDerivedPattern,
    .positions = ConstantSpan<std::int32_t>(&kFirstInstance)}};
constexpr std::array<RunTimeClassReference, 1> kDerivedNames{
    RunTimeClassReference{
        .stated = nullptr,
        .definition = &kRead,
        .pattern = &kReadPattern,
        .positions = ConstantSpan<std::int32_t>(&kFirstInstance)}};
const RunTimeClassPattern kReadPattern{
    .name = "p::Read#(T)",
    .base = {},
    .local_interfaces = {},
    .declared = {},
    .resolved_classes = ConstantSpan<RunTimeClassReference>(&kReadNames),
    .resolved_definitions = {},
    .definition_classes = {},
    .resolved_methods = {},
    .method_classes = {},
    .resolved_statics = {},
    .static_classes = {},
    .resolved_values = {},
    .prepare = &RecordPrepared};
const RunTimeClassPattern kDerivedPattern{
    .name = "p::Derived#(T)",
    .base =
        {.stated = nullptr,
         .definition = &kBase,
         .pattern = nullptr,
         .positions = ConstantSpan<std::int32_t>(&kFirstInstance)},
    .local_interfaces = {},
    .declared = {},
    .resolved_classes = ConstantSpan<RunTimeClassReference>(&kDerivedNames),
    .resolved_definitions = {},
    .definition_classes = {},
    .resolved_methods = {},
    .method_classes = {},
    .resolved_statics = {},
    .static_classes = {},
    .resolved_values = {},
    .prepare = &RecordPrepared};

// A run-time class's static properties are given their declared values once,
// after those of each class it extends and each its initializers ask for,
// whatever order the run loaded them in, so an initializer using one finds the
// values written for it (LRM 10.5); a class its own initialization reaches
// again is not waited for, and goes after it. Nothing is initialized before the
// run has linked it, which makes each one's static properties once.
TEST(RunTimeClassTest, AClassIsInitializedAfterTheClassesItUses) {
  RunTimeClassDictionary unlinked;
  Loading() = &unlinked;
  std::ignore = Loaded(&kBase, InstanceA());
  EXPECT_THROW(unlinked.InitializeAll(), InternalError);

  RunTimeClassDictionary run;
  Loading() = &run;
  std::ignore = run.Load(&kDerived, &kDerivedPattern, std::array{InstanceA()});
  PreparedSoFar().clear();
  InitializedSoFar().clear();
  run.Link();
  EXPECT_EQ(
      PreparedSoFar(),
      (std::vector<const ObjectDefinition*>{&kBase, &kDerived, &kRead}));
  EXPECT_TRUE(InitializedSoFar().empty());
  run.InitializeAll();
  EXPECT_EQ(
      InitializedSoFar(),
      (std::vector<const ObjectDefinition*>{&kBase, &kRead, &kDerived}));
}

// Two specializations of one class running one definition, applied to no
// instance, each stated whole before the program runs; and a class the run
// loads that extends the first.
auto StaticsOfFirst() noexcept -> GcObject*& {
  static GcObject* statics = nullptr;
  return statics;
}
auto StaticsOfSecond() noexcept -> GcObject*& {
  static GcObject* statics = nullptr;
  return statics;
}
extern const RunTimeClass kFirst;
extern const RunTimeClass kSecond;
constexpr std::array<const RunTimeClass*, 1> kFirstSupers{&kFirst};
constexpr std::array<const RunTimeClass*, 1> kSecondSupers{&kSecond};
constexpr std::array<const RunTimeClass*, 1> kFirstNames{&kSecond};
constexpr std::array<const RunTimeClass*, 1> kSecondNames{&kFirst};
// A class with no run-time class, which the first creates objects of and casts
// to where the second does so of one that has them.
const ObjectDefinition kPlain{
    .base = nullptr,
    .scope = nullptr,
    .class_object = nullptr,
    .create = &CreateObjectOf<GcObject>,
    .end = &EndObjectOf<GcObject>,
    .interfaces = {},
    .methods = nullptr,
    .summaries = {},
    .run_time_class_offset = 0,
    .static_property_offsets = {},
    .link = nullptr,
    .prepare = nullptr,
    .initialize = nullptr,
    .activate = nullptr};
const std::array<ResolvedDefinition, 1> kFirstDefinitions{
    ResolvedDefinition{.definition = &kPlain, .run_time_class = nullptr}};
constexpr std::array<ResolvedDefinition, 1> kSecondDefinitions{
    ResolvedDefinition{.definition = &kBase, .run_time_class = &kFirst}};
void MethodFirstCalls() {
}
void MethodSecondCalls() {
}
const std::array<ResolvedMethod, 1> kFirstMethods{ResolvedMethod{
    .code = &MethodFirstCalls, .accesses = nullptr, .run_time_class = nullptr}};
constexpr std::array<ResolvedMethod, 1> kSecondMethods{ResolvedMethod{
    .code = &MethodSecondCalls,
    .accesses = nullptr,
    .run_time_class = &kFirst}};
// The static property each names: the first the one cell of a class with no
// run-time class, which counts how often its namespace has been initialized for
// a reader of it, and the second one of those the first holds.
auto CellFirstNames() noexcept -> int& {
  static int cell = 0;
  return cell;
}
void InitializeWhatFirstNames() {
  ++CellFirstNames();
}
const std::array<ResolvedStatic, 1> kFirstStatics{ResolvedStatic{
    .cell = &CellFirstNames(),
    .initialize = &InitializeWhatFirstNames,
    .run_time_class = nullptr,
    .position = 0}};
constexpr std::array<ResolvedStatic, 1> kSecondStatics{ResolvedStatic{
    .cell = nullptr,
    .initialize = nullptr,
    .run_time_class = &kFirst,
    .position = 1}};
// The value each holds of one parameter the shared code reads.
const std::int32_t kValueOfFirst = 1;
const std::int32_t kValueOfSecond = 2;
const std::array<const void*, 1> kFirstValues{&kValueOfFirst};
const std::array<const void*, 1> kSecondValues{&kValueOfSecond};
const RunTimeClass kFirst{
    .name = "p::C#(1)",
    .definition = &kBase,
    .instances = {},
    .primary_supers = ConstantSpan<const RunTimeClass*>(&kFirstSupers),
    .transitive_interfaces = {},
    .resolved_classes = ConstantSpan<const RunTimeClass*>(&kFirstNames),
    .resolved_definitions =
        ConstantSpan<ResolvedDefinition>(&kFirstDefinitions),
    .resolved_methods = ConstantSpan<ResolvedMethod>(&kFirstMethods),
    .resolved_statics = ConstantSpan<ResolvedStatic>(&kFirstStatics),
    .resolved_values = ConstantSpan<const void*>(&kFirstValues),
    .prepare = &RecordPrepared,
    .statics = &StaticsOfFirst(),
    .loaded = nullptr};
const RunTimeClass kSecond{
    .name = "p::C#(2)",
    .definition = &kBase,
    .instances = {},
    .primary_supers = ConstantSpan<const RunTimeClass*>(&kSecondSupers),
    .transitive_interfaces = {},
    .resolved_classes = ConstantSpan<const RunTimeClass*>(&kSecondNames),
    .resolved_definitions =
        ConstantSpan<ResolvedDefinition>(&kSecondDefinitions),
    .resolved_methods = ConstantSpan<ResolvedMethod>(&kSecondMethods),
    .resolved_statics = ConstantSpan<ResolvedStatic>(&kSecondStatics),
    .resolved_values = ConstantSpan<const void*>(&kSecondValues),
    .prepare = &RecordPrepared,
    .statics = &StaticsOfSecond(),
    .loaded = nullptr};
void LinkExtendingFirst(const RunTimeClass* cls) {
  LinkRunTimeClass(cls, &kFirst, {});
}
const ObjectDefinition kExtendingFirst =
    InitializedClass(&kBase, &LinkExtendingFirst);

// Specializations sharing one definition are types of their own (LRM 8.25): a
// cast tells an object of one from an object of the other, each keeps its
// static properties apart, and the shared code reads through each what that
// one names, a class with run-time classes and one with none alike: an object
// it creates is of the type that one names, and a cast is toward that type. The
// program registers each, which makes its static properties; a
// class the run loads extends a stated one as it does a loaded one and is
// initialized after it. Each is initialized once however many ask, and starts
// keeping what its code samples once.
TEST(RunTimeClassTest, ClassesTheProgramStatesAreTypesOfTheirOwn) {
  const ObjectRef first = ObjectOf(&kFirst);
  EXPECT_TRUE(IsOf(first, &kFirst));
  EXPECT_FALSE(IsOf(first, &kSecond));

  Runtime keeping;
  auto held_by_first = NewStatics();
  const int* second_of_first = &held_by_first->first;
  ObjectRef statics_of_first = AdoptObject(held_by_first.release());
  ObjectRef statics_of_second = AdoptObject(NewStatics().release());
  GcObject* const object_of_first = ObjectRootOf(statics_of_first);
  GcObject* const object_of_second = ObjectRootOf(statics_of_second);
  KeepRunTimeClassStatics(keeping, &kFirst, std::move(statics_of_first));
  KeepRunTimeClassStatics(keeping, &kSecond, std::move(statics_of_second));
  EXPECT_EQ(RunTimeClassStatics(&kFirst), object_of_first);
  EXPECT_EQ(RunTimeClassStatics(&kSecond), object_of_second);
  EXPECT_EQ(RunTimeClassResolvedClass(&kFirst, 0), &kSecond);
  EXPECT_EQ(RunTimeClassResolvedClass(&kSecond, 0), &kFirst);
  const ObjectRef made_by_first = CreateObjectOfResolvedDefinition(&kFirst, 0);
  const ObjectRef made_by_second =
      CreateObjectOfResolvedDefinition(&kSecond, 0);
  EXPECT_EQ(ObjectRootOf(made_by_first)->definition, &kPlain);
  EXPECT_TRUE(IsOf(made_by_second, &kFirst));
  const auto is_what_it_names = [](const ObjectRef& ref,
                                   const RunTimeClass* cls) {
    return ObjectRootOf(DynamicCastToResolvedDefinition(ref, cls, 0)) !=
           nullptr;
  };
  EXPECT_TRUE(is_what_it_names(made_by_first, &kFirst));
  EXPECT_FALSE(is_what_it_names(made_by_first, &kSecond));
  EXPECT_TRUE(is_what_it_names(made_by_second, &kSecond));
  EXPECT_FALSE(is_what_it_names(made_by_second, &kFirst));
  EXPECT_FALSE(is_what_it_names(ObjectOf(&kSecond), &kSecond));
  EXPECT_EQ(RunTimeClassResolvedMethod(&kFirst, 0), &MethodFirstCalls);
  EXPECT_EQ(RunTimeClassResolvedMethod(&kSecond, 0), &MethodSecondCalls);
  EXPECT_EQ(RunTimeClassOfResolvedMethod(&kFirst, 0), nullptr);
  EXPECT_EQ(RunTimeClassOfResolvedMethod(&kSecond, 0), &kFirst);
  EXPECT_EQ(RunTimeClassResolvedStatic(&kFirst, 0), &CellFirstNames());
  EXPECT_EQ(RunTimeClassResolvedStatic(&kSecond, 0), second_of_first);
  EXPECT_EQ(RunTimeClassResolvedValue(&kFirst, 0), &kValueOfFirst);
  EXPECT_EQ(RunTimeClassResolvedValue(&kSecond, 0), &kValueOfSecond);
  EXPECT_EQ(
      NameBelowRunTimeClass(&kFirst, String("::f")).View(), "p::C#(1)::f");
  EXPECT_EQ(NameBelowRunTimeClass(&kSecond, String("")).View(), "p::C#(2)");
  Runtime initializing;
  InitializedSoFar().clear();
  InitializeResolvedStatic(initializing, &kFirst, 0);
  InitializeResolvedDefinition(initializing, &kFirst, 0);
  EXPECT_EQ(CellFirstNames(), 1);
  EXPECT_TRUE(InitializedSoFar().empty());
  InitializeResolvedStatic(initializing, &kSecond, 0);
  InitializeResolvedDefinition(initializing, &kSecond, 0);
  EXPECT_EQ(InitializedSoFar(), (std::vector<const ObjectDefinition*>{&kBase}));

  RunTimeClassDictionary run;
  Loading() = &run;
  const RunTimeClass* extending = Loaded(&kExtendingFirst, InstanceA());
  PreparedSoFar().clear();
  InitializedSoFar().clear();
  ActivatedSoFar().clear();
  run.Register(&kFirst);
  run.Register(&kSecond);
  EXPECT_THROW(run.Register(extending), InternalError);
  run.Link();
  EXPECT_EQ(
      PreparedSoFar(),
      (std::vector<const ObjectDefinition*>{&kBase, &kBase, &kExtendingFirst}));
  run.Initialize(extending);
  run.InitializeAll();
  EXPECT_EQ(
      InitializedSoFar(),
      (std::vector<const ObjectDefinition*>{&kBase, &kExtendingFirst, &kBase}));
  EXPECT_TRUE(ActivatedSoFar().empty());
  run.ActivateAll();
  EXPECT_EQ(
      ActivatedSoFar(),
      (std::vector<const RunTimeClass*>{&kFirst, &kSecond, extending}));
  const ObjectRef derived = ObjectOf(extending);
  EXPECT_TRUE(IsOf(derived, &kFirst));
  EXPECT_FALSE(IsOf(derived, &kSecond));
  EXPECT_EQ(RunTimeClassPrimarySuper(extending, 0), &kFirst);
}

// Two specializations of one class running one definition, each a type of two
// instances. The first extends a class of its second instance, implements an
// interface class of its first, declares a class inside it, and names at each
// kind of position a class of its instances taken in the other order; the
// second names there one the program states whole, or one with no run-time
// class.
const std::array<std::int32_t, 1> kSecondInstance{1};
constexpr std::array<std::int32_t, 2> kSwapped{1, 0};
const ObjectDefinition kShared = InitializedClass(&kBase, nullptr);
const ObjectDefinition kNested = InitializedClass(nullptr, nullptr);
extern const RunTimeClassPattern kOnePattern;
const RunTimeClassPattern kNestedPattern{
    .name = "p::C#(1)::Nested",
    .base = {},
    .local_interfaces = {},
    .declared = {},
    .resolved_classes = {},
    .resolved_definitions = {},
    .definition_classes = {},
    .resolved_methods = {},
    .method_classes = {},
    .resolved_statics = {},
    .static_classes = {},
    .resolved_values = {},
    .prepare = nullptr};
constexpr RunTimeClassReference kOneSwapped{
    .stated = nullptr,
    .definition = &kShared,
    .pattern = &kOnePattern,
    .positions = ConstantSpan<std::int32_t>(&kSwapped)};
const std::array<RunTimeClassReference, 1> kOneNames{kOneSwapped};
const std::array<RunTimeClassReference, 1> kOneInterfaces{RunTimeClassReference{
    .stated = nullptr,
    .definition = &kLeafIface,
    .pattern = nullptr,
    .positions = ConstantSpan<std::int32_t>(&kFirstInstance)}};
const std::array<RunTimeClassReference, 1> kOneDeclares{RunTimeClassReference{
    .stated = nullptr,
    .definition = &kNested,
    .pattern = &kNestedPattern,
    .positions = ConstantSpan<std::int32_t>(&kFirstInstance)}};
const std::array<ResolvedDefinition, 1> kOneDefinitions{
    ResolvedDefinition{.definition = &kShared, .run_time_class = nullptr}};
const std::array<ResolvedStatic, 1> kOneStatics{ResolvedStatic{
    .cell = nullptr,
    .initialize = nullptr,
    .run_time_class = nullptr,
    .position = 1}};
const RunTimeClassPattern kOnePattern{
    .name = "p::C#(1)",
    .base =
        {.stated = nullptr,
         .definition = &kBase,
         .pattern = nullptr,
         .positions = ConstantSpan<std::int32_t>(&kSecondInstance)},
    .local_interfaces = ConstantSpan<RunTimeClassReference>(&kOneInterfaces),
    .declared = ConstantSpan<RunTimeClassReference>(&kOneDeclares),
    .resolved_classes = ConstantSpan<RunTimeClassReference>(&kOneNames),
    .resolved_definitions = ConstantSpan<ResolvedDefinition>(&kOneDefinitions),
    .definition_classes = ConstantSpan<RunTimeClassReference>(&kOneNames),
    .resolved_methods = ConstantSpan<ResolvedMethod>(&kFirstMethods),
    .method_classes = ConstantSpan<RunTimeClassReference>(&kOneNames),
    .resolved_statics = ConstantSpan<ResolvedStatic>(&kOneStatics),
    .static_classes = ConstantSpan<RunTimeClassReference>(&kOneNames),
    .resolved_values = ConstantSpan<const void*>(&kFirstValues),
    .prepare = nullptr};
const std::array<RunTimeClassReference, 1> kTwoNames{RunTimeClassReference{
    .stated = &kFirst,
    .definition = nullptr,
    .pattern = nullptr,
    .positions = {}}};
const std::array<RunTimeClassReference, 1> kNoRunTimeClass{};
const RunTimeClassPattern kTwoPattern{
    .name = "p::C#(2)",
    .base =
        {.stated = nullptr,
         .definition = &kBase,
         .pattern = nullptr,
         .positions = ConstantSpan<std::int32_t>(&kFirstInstance)},
    .local_interfaces = {},
    .declared = {},
    .resolved_classes = ConstantSpan<RunTimeClassReference>(&kTwoNames),
    .resolved_definitions =
        ConstantSpan<ResolvedDefinition>(&kFirstDefinitions),
    .definition_classes = ConstantSpan<RunTimeClassReference>(&kNoRunTimeClass),
    .resolved_methods = ConstantSpan<ResolvedMethod>(&kFirstMethods),
    .method_classes = ConstantSpan<RunTimeClassReference>(&kTwoNames),
    .resolved_statics = ConstantSpan<ResolvedStatic>(&kFirstStatics),
    .static_classes = ConstantSpan<RunTimeClassReference>(&kNoRunTimeClass),
    .resolved_values = ConstantSpan<const void*>(&kSecondValues),
    .prepare = nullptr};

// What the program states of a specialization's run-time classes is filled in
// for each tuple of instances (LRM 6.22, 8.25): two specializations sharing a
// definition are types of their own on the same instances, and one of them on
// the instances in two orders is two types, each naming the other where its
// code names itself with its parameters exchanged. A class declared inside is
// loaded though nothing names it.
TEST(RunTimeClassTest, APatternIsFilledInForEachTupleOfInstances) {
  RunTimeClassDictionary run;
  Loading() = &run;
  const std::array<Scope*, 2> in_order{InstanceA(), InstanceB()};
  const std::array<Scope*, 2> swapped{InstanceB(), InstanceA()};
  const RunTimeClass* one = run.Load(&kShared, &kOnePattern, in_order);
  const RunTimeClass* two = run.Load(&kShared, &kTwoPattern, in_order);
  EXPECT_NE(one, two);
  EXPECT_EQ(run.Load(&kShared, &kOnePattern, in_order), one);
  InitializedSoFar().clear();
  run.Link();
  const RunTimeClass* one_swapped = run.Load(&kShared, &kOnePattern, swapped);
  EXPECT_NE(one, one_swapped);

  EXPECT_EQ(NameBelowRunTimeClass(one, String("::f")).View(), "p::C#(1)::f");
  EXPECT_EQ(NameBelowRunTimeClass(two, String("")).View(), "p::C#(2)");
  EXPECT_EQ(RunTimeClassPrimarySuper(one, 0), Loaded(&kBase, InstanceB()));
  EXPECT_EQ(
      RunTimeClassPrimarySuper(one_swapped, 0), Loaded(&kBase, InstanceA()));
  EXPECT_EQ(RunTimeClassPrimarySuper(two, 0), Loaded(&kBase, InstanceA()));

  EXPECT_EQ(RunTimeClassResolvedClass(one, 0), one_swapped);
  EXPECT_EQ(RunTimeClassResolvedClass(one_swapped, 0), one);
  EXPECT_EQ(RunTimeClassResolvedClass(two, 0), &kFirst);
  EXPECT_EQ(RunTimeClassOfResolvedMethod(one, 0), one_swapped);
  EXPECT_EQ(RunTimeClassOfResolvedMethod(two, 0), &kFirst);
  EXPECT_EQ(RunTimeClassResolvedMethod(one, 0), &MethodFirstCalls);
  EXPECT_EQ(RunTimeClassResolvedValue(one, 0), &kValueOfFirst);
  EXPECT_EQ(RunTimeClassResolvedValue(two, 0), &kValueOfSecond);
  Runtime keeping;
  auto held = NewStatics();
  const int* second_kept = &held->first;
  KeepRunTimeClassStatics(keeping, one_swapped, AdoptObject(held.release()));
  EXPECT_EQ(RunTimeClassResolvedStatic(one, 0), second_kept);
  EXPECT_EQ(RunTimeClassResolvedStatic(two, 0), &CellFirstNames());

  const ObjectRef object = ObjectOf(one);
  EXPECT_TRUE(IsOf(object, one));
  EXPECT_FALSE(IsOf(object, two));
  EXPECT_FALSE(IsOf(object, one_swapped));
  EXPECT_TRUE(IsOf(object, Loaded(&kLeafIface, InstanceA())));
  EXPECT_FALSE(IsOf(object, Loaded(&kLeafIface, InstanceB())));
  EXPECT_TRUE(IsOf(CreateObjectOfResolvedDefinition(one, 0), one_swapped));
  EXPECT_EQ(
      ObjectRootOf(CreateObjectOfResolvedDefinition(two, 0))->definition,
      &kPlain);

  // Loading one more is refused by now, so this finds the one its declaring
  // class had loaded.
  EXPECT_NE(
      run.Load(&kNested, &kNestedPattern, std::array{InstanceA()}), nullptr);
}

}  // namespace

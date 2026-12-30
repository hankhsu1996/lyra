#include "lyra/runtime/object_ref.hpp"

#include <array>
#include <cstddef>
#include <gtest/gtest.h>
#include <memory>
#include <new>
#include <tuple>

#include "lyra/abi/records.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/class_definition.hpp"
#include "lyra/value/constant_span.hpp"
#include "lyra/value/object_ref.hpp"
#include "tests/base/written_at.hpp"

namespace {

using lyra::test::kWrittenAt;

using lyra::abi::InterfaceRow;
using lyra::abi::ObjectDefinition;
using lyra::runtime::AdoptObject;
using lyra::runtime::CreateObjectOf;
using lyra::runtime::CreateObjectOfClass;
using lyra::runtime::Dispatch;
using lyra::runtime::DynamicCast;
using lyra::runtime::EndObjectOf;
using lyra::runtime::GcObject;
using lyra::runtime::InterfaceDispatch;
using lyra::runtime::IsOfClass;
using lyra::runtime::SelfHandle;
using lyra::value::ConstantSpan;
using lyra::value::ObjectRef;

// The definition of a class `T` extending `base`, whose objects end as `T`'s,
// implementing `interfaces` and dispatching through `methods`.
template <typename T>
constexpr auto DefinitionOf(
    const ObjectDefinition* base, ConstantSpan<InterfaceRow> interfaces = {},
    const void* methods = nullptr) -> ObjectDefinition {
  return ObjectDefinition{
      .base = base,
      .scope = nullptr,
      .class_object = nullptr,
      .create = &CreateObjectOf<T>,
      .end = &EndObjectOf<T>,
      .interfaces = interfaces,
      .methods = methods,
      .summaries = {},
      .run_time_class_offset = 0,
      .static_property_offsets = {},
      .link = nullptr,
      .prepare = nullptr,
      .initialize = nullptr,
      .activate = nullptr};
}

// Every object the runtime holds is one of a class extending the part every
// object starts with, which is what holds its creator's reference until a
// handle takes it over, and is ended as its class's definition says.
class Counted : public GcObject {
 public:
  Counted() {
    ++alive_;
  }
  Counted(const Counted&) = delete;
  auto operator=(const Counted&) -> Counted& = delete;
  Counted(Counted&&) = delete;
  auto operator=(Counted&&) -> Counted& = delete;
  ~Counted() {
    --alive_;
  }

  static auto Alive() -> int {
    return alive_;
  }
  static void CountAfresh() {
    alive_ = 0;
  }

 private:
  static inline int alive_ = 0;
};

constexpr ObjectDefinition kCounted = DefinitionOf<Counted>(nullptr);

// A class whose members are entered by code that knows only their code.
class Scaled : public GcObject {
 public:
  explicit Scaled(int value) : value_(value) {
  }
  auto ScaleBy(int factor) noexcept -> int {
    value_ *= factor;
    return value_;
  }
  static auto Twice(int value) -> int {
    return 2 * value;
  }

 private:
  int value_;
};

// A new object of `T`, of the class `definition` defines, held by the handle
// its creation answers.
template <typename T>
auto Create(const ObjectDefinition& definition) -> ObjectRef {
  auto object = std::make_unique<T>();
  object->definition = &definition;
  return AdoptObject(object.release());
}

class ObjectRefTest : public ::testing::Test {
 protected:
  void SetUp() override {
    Counted::CountAfresh();
  }
};

// A handle naming nothing (LRM 8.4) is every byte of it zero, whatever lay
// where it is made, since generated code states one as data and never asks the
// library for it.
TEST_F(ObjectRefTest, ANullHandleIsAllZeroBytes) {
  using Bytes = std::array<std::byte, sizeof(ObjectRef)>;
  alignas(ObjectRef) Bytes storage{};
  storage.fill(std::byte{0xff});
  ::new (static_cast<void*>(storage.data())) ObjectRef();
  EXPECT_EQ(storage, Bytes{});
}

TEST_F(ObjectRefTest, LastReferenceDropReleasesObject) {
  {
    auto a = Create<Counted>(kCounted);
    EXPECT_EQ(Counted::Alive(), 1);
  }
  EXPECT_EQ(Counted::Alive(), 0);
}

// Code that learns only as it runs which class it creates an object of (LRM
// 8.7, 8.25) has the class's definition make it: the object is of that class,
// and the handle it is made into is the one thing holding it.
TEST_F(ObjectRefTest, ADefinitionCreatesAnObjectOfItsClass) {
  {
    const ObjectRef made = CreateObjectOfClass(&kCounted);
    EXPECT_EQ(Counted::Alive(), 1);
    EXPECT_EQ(made.Object<GcObject>(kWrittenAt)->definition, &kCounted);
  }
  EXPECT_EQ(Counted::Alive(), 0);
}

// A method entered by its code alone is handed the object it runs on first, as
// the root every object starts with, and one of no object is handed none (LRM
// 8.10).
TEST_F(ObjectRefTest, AMethodIsEnteredByItsCode) {
  using OnObject = auto (*)(GcObject*, int)->int;
  using OnNone = auto (*)(int)->int;
  Scaled object(3);
  const OnObject scale = lyra::runtime::MethodEntry<&Scaled::ScaleBy>::kCode;
  const OnNone twice = lyra::runtime::MethodEntry<&Scaled::Twice>::kCode;
  EXPECT_EQ(scale(&object, 5), 15);
  EXPECT_EQ(twice(5), 10);
}

// An object's first word is its class's definition, which is where every
// backend reads it, whichever bases the library gives the root.
TEST_F(ObjectRefTest, AnObjectStartsWithItsDefinition) {
  const auto a = Create<Counted>(kCounted);
  const GcObject& object = *a.Object<GcObject>(kWrittenAt);
  EXPECT_EQ(
      static_cast<const void*>(&object.definition),
      static_cast<const void*>(&object));
  EXPECT_EQ(object.definition, &kCounted);
}

// An object refers to itself from its first moment, so a reference its
// constructor hands out shares ownership with the one `new` answers.
class Registers : public Counted {
 public:
  Registers() {
    last_ = SelfHandle(this);
  }

  static auto Last() -> ObjectRef& {
    return last_;
  }

 private:
  static inline ObjectRef last_;
};

constexpr ObjectDefinition kRegisters = DefinitionOf<Registers>(&kCounted);

TEST_F(ObjectRefTest, ConstructorHandsOutAReferenceToItself) {
  {
    auto a = Create<Registers>(kRegisters);
    EXPECT_EQ(a, Registers::Last());
    a = ObjectRef{};
    EXPECT_EQ(Counted::Alive(), 1);
    Registers::Last() = ObjectRef{};
  }
  EXPECT_EQ(Counted::Alive(), 0);
}

TEST_F(ObjectRefTest, ReferenceCopyRetainsObject) {
  {
    auto a = Create<Counted>(kCounted);
    {
      auto b = a;
      EXPECT_EQ(Counted::Alive(), 1);
    }
    EXPECT_EQ(Counted::Alive(), 1);
  }
  EXPECT_EQ(Counted::Alive(), 0);
}

TEST_F(ObjectRefTest, ReassignmentReleasesPrevious) {
  auto a = Create<Counted>(kCounted);
  a = Create<Counted>(kCounted);
  EXPECT_EQ(Counted::Alive(), 1);
}

TEST_F(ObjectRefTest, IdentityByObject) {
  auto a = Create<Counted>(kCounted);
  auto b = a;
  auto c = Create<Counted>(kCounted);
  EXPECT_EQ(a, b);
  EXPECT_NE(a, c);
}

TEST_F(ObjectRefTest, NullReferenceEquality) {
  ObjectRef a;
  ObjectRef b(nullptr);
  EXPECT_EQ(a, b);
  auto c = Create<Counted>(kCounted);
  EXPECT_NE(a, c);
  c = ObjectRef{};
  EXPECT_EQ(c, a);
  EXPECT_EQ(Counted::Alive(), 0);
}

TEST_F(ObjectRefTest, OpeningANullReferenceIsTheDesignsFailure) {
  ObjectRef a;
  EXPECT_THROW(
      std::ignore = a.Object<Counted>(kWrittenAt), lyra::SimulationError);
}

// Is a Counted so that reclaiming a node is observable; a node holding only a
// reference would be reclaimed or leaked with the same result.
struct Node : Counted {
  int value = 0;
  ObjectRef next;
};

constexpr ObjectDefinition kNode = DefinitionOf<Node>(&kCounted);

TEST_F(ObjectRefTest, SelfReferentialAcyclicChainReclaims) {
  auto head = Create<Node>(kNode);
  auto tail = Create<Node>(kNode);
  head.Object<Node>(kWrittenAt)->value = 1;
  tail.Object<Node>(kWrittenAt)->value = 2;
  head.Object<Node>(kWrittenAt)->next = tail;
  EXPECT_EQ(
      head.Object<Node>(kWrittenAt)->next.Object<Node>(kWrittenAt)->value, 2);
  EXPECT_EQ(Counted::Alive(), 2);
  // Dropping the head releases the reference it holds, which is the only thing
  // keeping the tail alive besides the local one.
  head = ObjectRef{};
  EXPECT_EQ(Counted::Alive(), 1);
  tail = ObjectRef{};
  EXPECT_EQ(Counted::Alive(), 0);
}

// A lineage of two classes, a class outside it, and two interface classes,
// the second extending the first: `Base` implements `Named`, and `Heir` extends
// it and implements `Ranked`, which extends `Named`, so `Named` is reached
// along two paths and is one interface of `Heir` (LRM 8.26.6.3).
struct Base : GcObject {
  [[nodiscard]] auto Myself() -> ObjectRef {
    return SelfHandle(this);
  }
};
struct Heir : Base {};
struct Unrelated : GcObject {};

// An interface class's definition is its identity; no object is of it alone.
constexpr ObjectDefinition kNamed{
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
    .link = nullptr,
    .prepare = nullptr,
    .initialize = nullptr,
    .activate = nullptr};
constexpr ObjectDefinition kRanked{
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
    .link = nullptr,
    .prepare = nullptr,
    .initialize = nullptr,
    .activate = nullptr};

// The table type the class introducing a behavior declares, and the one a
// class extending it declares over it, as generated code lays tables out: the
// bodies of what the class it extends introduced first.
struct BaseTable {
  int (*level)(GcObject*, int);
};
struct HeirTable : BaseTable {
  int (*depth)(GcObject*);
};
struct NamedTable {
  int (*name)(GcObject*);
};
struct RankedTable {
  int (*rank)(GcObject*);
};

// Each body reads the object it was dispatched on, which is the object the
// call was made on: how many classes deep its class is in its lineage.
auto LineageDepthOf(const GcObject* self) -> int {
  int depth = 0;
  for (const ObjectDefinition* cls = self->definition; cls != nullptr;
       cls = cls->base) {
    ++depth;
  }
  return depth;
}
auto BaseLevel(GcObject* self, int bias) -> int {
  return (10 * LineageDepthOf(self)) + bias;
}
auto HeirLevel(GcObject* self, int bias) -> int {
  return (20 * LineageDepthOf(self)) + bias;
}
auto HeirDepth(GcObject* self) -> int {
  return 2 * LineageDepthOf(self);
}
auto BaseName(GcObject* self) -> int {
  return 100 * LineageDepthOf(self);
}
auto HeirRank(GcObject* self) -> int {
  return 300 * LineageDepthOf(self);
}

constexpr BaseTable kBaseMethods{.level = &BaseLevel};
constexpr HeirTable kHeirMethods{{.level = &HeirLevel}, &HeirDepth};
constexpr NamedTable kNamedMethods{.name = &BaseName};
constexpr RankedTable kRankedMethods{.rank = &HeirRank};

constexpr std::array kBaseRows{
    InterfaceRow{.of = &kNamed, .table = &kNamedMethods, .summaries = {}}};
constexpr std::array kHeirRows{
    InterfaceRow{.of = &kNamed, .table = &kNamedMethods, .summaries = {}},
    InterfaceRow{.of = &kRanked, .table = &kRankedMethods, .summaries = {}}};

constexpr ObjectDefinition kBase = DefinitionOf<Base>(
    nullptr, ConstantSpan<InterfaceRow>(&kBaseRows), &kBaseMethods);
constexpr ObjectDefinition kHeir = DefinitionOf<Heir>(
    &kBase, ConstantSpan<InterfaceRow>(&kHeirRows), &kHeirMethods);
constexpr ObjectDefinition kUnrelated = DefinitionOf<Unrelated>(nullptr);

// An object is of its own class, of every class its class extends, and of
// every interface class its class implements, whichever class it extends
// implements it; of nothing else (LRM 8.16, 8.26.5).
TEST_F(ObjectRefTest, AnObjectIsOfItsLineageAndItsInterfaceClasses) {
  EXPECT_TRUE(IsOfClass(&kHeir, &kHeir));
  EXPECT_TRUE(IsOfClass(&kHeir, &kBase));
  EXPECT_TRUE(IsOfClass(&kHeir, &kNamed));
  EXPECT_TRUE(IsOfClass(&kHeir, &kRanked));
  EXPECT_FALSE(IsOfClass(&kBase, &kHeir));
  EXPECT_FALSE(IsOfClass(&kBase, &kRanked));
  EXPECT_FALSE(IsOfClass(&kUnrelated, &kBase));
}

// A `$cast` answers the handle it was handed where the object is of the class
// asked about, and one referring to no object otherwise; a handle referring to
// no object answers one referring to none (LRM 8.16).
TEST_F(ObjectRefTest, ADynamicCastAsksTheObject) {
  const ObjectRef heir = Create<Heir>(kHeir);
  EXPECT_EQ(DynamicCast(heir, &kBase), heir);
  EXPECT_EQ(DynamicCast(heir, &kRanked), heir);
  const ObjectRef base = Create<Base>(kBase);
  EXPECT_FALSE(static_cast<bool>(DynamicCast(base, &kHeir)));
  EXPECT_FALSE(static_cast<bool>(DynamicCast(base, &kRanked)));
  EXPECT_FALSE(static_cast<bool>(DynamicCast(ObjectRef{}, &kBase)));
}

// A call dispatching on a behavior reads the table of the object's class as
// the introducer's table type, which a table of a class extending the
// introducer begins with, so the object's own class's body runs (LRM 8.20).
TEST_F(ObjectRefTest, ADispatchRunsTheBodyOfTheObjectsClass) {
  const ObjectRef heir = Create<Heir>(kHeir);
  const ObjectRef base = Create<Base>(kBase);
  EXPECT_EQ(
      (Dispatch<BaseTable, &BaseTable::level>(
          *heir.Object<GcObject>(kWrittenAt), 1)),
      41);
  EXPECT_EQ(
      (Dispatch<BaseTable, &BaseTable::level>(
          *base.Object<GcObject>(kWrittenAt), 1)),
      11);
  EXPECT_EQ(
      (Dispatch<HeirTable, &HeirTable::depth>(
          *heir.Object<GcObject>(kWrittenAt))),
      4);
}

// A call through an interface class's handle reads the table the object's
// class gives that interface class, found among those its definition lists,
// whichever class of its lineage implements it (LRM 8.26.5).
TEST_F(ObjectRefTest, AnInterfaceCallRunsTheTableTheObjectsClassGives) {
  const ObjectRef heir = Create<Heir>(kHeir);
  EXPECT_EQ(
      (InterfaceDispatch<NamedTable, &NamedTable::name, &kNamed>(
          *heir.Object<GcObject>(kWrittenAt))),
      200);
  EXPECT_EQ(
      (InterfaceDispatch<RankedTable, &RankedTable::rank, &kRanked>(
          *heir.Object<GcObject>(kWrittenAt))),
      600);
}

// `this` names the object its body runs on, the same object every handle to
// it names, whichever class of its lineage the body is of (LRM 8.11).
TEST_F(ObjectRefTest, SelfHandleNamesTheObjectItsBodyRunsOn) {
  const ObjectRef heir = Create<Heir>(kHeir);
  EXPECT_EQ(heir.Object<Heir>(kWrittenAt)->Myself(), heir);
  EXPECT_EQ(heir.Object<Base>(kWrittenAt)->Myself(), heir);
}

}  // namespace

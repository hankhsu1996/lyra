#include "lyra/runtime/class_definition.hpp"

#include <cstddef>
#include <cstdint>
#include <deque>
#include <gtest/gtest.h>
#include <memory>
#include <string>
#include <tuple>
#include <utility>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/hierarchy_segment.hpp"
#include "lyra/runtime/interface_port_connections.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/value/object_ref.hpp"
#include "tests/base/written_at.hpp"

namespace {

using lyra::test::kWrittenAt;

using lyra::InternalError;
using lyra::SimulationError;
using lyra::abi::ObjectDefinition;
using lyra::abi::ScopeInfo;
using lyra::runtime::AdoptObject;
using lyra::runtime::CurrentRuntime;
using lyra::runtime::EndObjectOf;
using lyra::runtime::GcObject;
using lyra::runtime::HierarchySegment;
using lyra::runtime::OwnedObject;
using lyra::runtime::RequireScopeClass;
using lyra::runtime::Scope;
using lyra::value::ObjectRef;

// A definition is a constant the unit declaring its class emits, so every one
// here is one too, naming what it reaches by address the way an emitted one
// does.

constexpr lyra::abi::DefinitionRecord kDefinition{
    .time_unit_power = -9, .time_precision_power = -9};

constexpr ScopeInfo kScopeInfo{
    .scope_declarations =
        {.definition = &kDefinition,
         .elaborated = {},
         .lexical = {},
         .data_objects = {},
         .ports = {},
         .may_be_taken_over = {},
         .type_parameters = {},
         .def_params = {},
         .param_assigns = {},
         .exports = {}},
    .bind_child_ports = nullptr,
    .resolve = nullptr,
    .initialize = nullptr,
    .create_processes = nullptr};

// The definition of a class of the design hierarchy extending `base`, whose
// instances end as the library's scope.
constexpr auto ScopeClass(const ObjectDefinition* base) -> ObjectDefinition {
  return ObjectDefinition{
      .base = base,
      .scope = &kScopeInfo,
      .class_object = nullptr,
      .create = nullptr,
      .end = &EndObjectOf<Scope>,
      .interfaces = {},
      .methods = nullptr,
      .summaries = {},
      .run_time_class_offset = 0,
      .static_property_offsets = {},
      .link = nullptr,
      .prepare = nullptr,
      .initialize = nullptr,
      .activate = nullptr};
}

constexpr ObjectDefinition kRoot = ScopeClass(nullptr);
constexpr ObjectDefinition kOuter = ScopeClass(nullptr);
constexpr ObjectDefinition kMiddle = ScopeClass(nullptr);
constexpr ObjectDefinition kInner = ScopeClass(nullptr);
constexpr ObjectDefinition kOuterExtended = ScopeClass(&kOuter);
constexpr ObjectDefinition kOther = ScopeClass(nullptr);

// A class no instance of the design hierarchy is built of.
constexpr ObjectDefinition kPlain{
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

// A scope's segment, declared under `name` as an instance is. Each record is
// kept for the whole test, as a unit's constant is kept for the whole run.
auto Segment(const char* name) -> HierarchySegment {
  static std::deque<lyra::abi::ElaboratedScopeRecord> records;
  records.push_back(
      lyra::abi::ElaboratedScopeRecord{
          .name = name, .kind = 0, .implicitly_named = 0});
  return HierarchySegment{&records.back(), {}};
}

// A scope created of `definition`'s class and then given its place under
// `parent`, as a scope's constructor gives it.
auto PlacedScope(
    Scope* parent, const HierarchySegment& segment,
    const ObjectDefinition* definition) -> OwnedObject<Scope> {
  auto scope = std::make_unique<Scope>();
  scope->definition = definition;
  scope->SetPlace(parent, segment);
  return OwnedObject<Scope>(scope.release());
}

// A scope is built of a class stating what only a scope class has. A class
// stating none is refused as the class of one.
TEST(ClassDefinitionTest, AScopeIsBuiltOfAScopeClass) {
  const lyra::runtime::Runtime run;
  const auto built = PlacedScope(nullptr, Segment("u"), &kOuter);
  EXPECT_EQ(built->definition, &kOuter);
  EXPECT_EQ(&built->Info(), &kScopeInfo);
  EXPECT_EQ(built->DisplaySegment(), "u");

  EXPECT_THROW(std::ignore = RequireScopeClass(&kPlain), InternalError);
}

// An upward name starts at an instance above the one naming it whose class is
// the one the name was resolved against, or extends it, past as many such
// instances as the search passed -- several stand there where a design element
// holds an instance of itself (LRM 27.2); past the topmost such ancestor, a
// top-level instance of that class is where it starts (LRM 23.8). Every
// instance a resolution covered has one, so a scope with none is a compiler
// fault.
TEST(ClassDefinitionTest, AnUpwardNameStartsAtTheInstanceOfItsClassItReached) {
  const lyra::runtime::Runtime run;
  const auto root = PlacedScope(nullptr, HierarchySegment{}, &kRoot);
  Scope* outer =
      Scope::Attach(PlacedScope(root.get(), Segment("top"), &kOuterExtended));
  Scope* other =
      Scope::Attach(PlacedScope(root.get(), Segment("side"), &kOther));
  Scope* middle = Scope::Attach(PlacedScope(outer, Segment("m"), &kMiddle));
  Scope* nested = Scope::Attach(PlacedScope(middle, Segment("n"), &kMiddle));
  Scope* inner = Scope::Attach(PlacedScope(nested, Segment("i"), &kInner));

  EXPECT_EQ(inner->EnclosingScope(&kMiddle, 0), nested);
  EXPECT_EQ(inner->EnclosingScope(&kMiddle, 1), middle);
  EXPECT_EQ(inner->EnclosingScope(&kOuterExtended, 0), outer);
  EXPECT_EQ(inner->EnclosingScope(&kOuter, 0), outer);
  EXPECT_EQ(inner->EnclosingScope(&kOther, 0), other);
  EXPECT_THROW(std::ignore = inner->EnclosingScope(&kInner, 0), InternalError);
  EXPECT_THROW(std::ignore = inner->EnclosingScope(&kMiddle, 2), InternalError);
}

// Which phases ran, and on which object the last of them was entered.
struct PhasesRun {
  std::string order;
  const GcObject* entered = nullptr;
};

auto PhasesSoFar() -> PhasesRun& {
  static PhasesRun run;
  return run;
}

// The entries a class's definition holds for its phases, each handed the
// scope as the root every object is.
void Enter(GcObject* self, char phase) {
  PhasesSoFar().order += phase;
  PhasesSoFar().entered = self;
}
void Resolve(GcObject* self) {
  Enter(self, 'r');
}
void Initialize(GcObject* self) {
  Enter(self, 'i');
}
void CreateProcesses(GcObject* self) {
  Enter(self, 'c');
}

// A scope class a target builds as a C++ class of its own, holding something
// only that class's end lets go of.
class OwnClassScope : public Scope {
 public:
  explicit OwnClassScope(std::shared_ptr<int> held) : held_(std::move(held)) {
  }

 private:
  std::shared_ptr<int> held_;
};

const ScopeInfo kOwnClassScopeInfo{
    .scope_declarations =
        {.definition = &kDefinition,
         .elaborated = {},
         .lexical = {},
         .data_objects = {},
         .ports = {},
         .may_be_taken_over = {},
         .type_parameters = {},
         .def_params = {},
         .param_assigns = {},
         .exports = {}},
    .bind_child_ports = nullptr,
    .resolve = &Resolve,
    .initialize = &Initialize,
    .create_processes = &CreateProcesses};

const ObjectDefinition kOwnClassScope{
    .base = nullptr,
    .scope = &kOwnClassScopeInfo,
    .class_object = nullptr,
    .create = nullptr,
    .end = &EndObjectOf<OwnClassScope>,
    .interfaces = {},
    .methods = nullptr,
    .summaries = {},
    .run_time_class_offset = 0,
    .static_property_offsets = {},
    .link = nullptr,
    .prepare = nullptr,
    .initialize = nullptr,
    .activate = nullptr};

// An owner holds every scope as a scope, so driving one through its phases runs
// what its own class's definition states of each, and letting go of it ends
// the class it was built as, and not only the part every scope shares.
TEST(ClassDefinitionTest, AScopeIsDrivenAndEndedAsTheClassItWasBuiltAs) {
  const lyra::runtime::Runtime run;
  const auto held = std::make_shared<int>(0);
  auto own = std::make_unique<OwnClassScope>(held);
  own->definition = &kOwnClassScope;
  own->SetPlace(nullptr, Segment("u"));
  OwnedObject<Scope> built(own.release());
  PhasesSoFar() = PhasesRun{};
  built->Resolve();
  built->Initialize();
  built->CreateProcesses();
  EXPECT_EQ(PhasesSoFar().order, "ric");
  EXPECT_EQ(PhasesSoFar().entered, built.get());
  EXPECT_EQ(held.use_count(), 2);
  built.reset();
  EXPECT_EQ(held.use_count(), 1);
}

// The instances a scope holds, each one's port connected to the port of the
// next and the last one's to none of theirs, and the ones connected so far.
struct ConnectedInTurn {
  std::vector<Scope*> children;
  std::vector<std::size_t> made;
};

auto InTurn() -> ConnectedInTurn& {
  static ConnectedInTurn connected;
  return connected;
}

constexpr std::int64_t kPort = 5;

void ConnectInTurn(GcObject* self) {
  EXPECT_EQ(InTurn().children.front()->Parent(), self);
  for (std::size_t at = 0; at < InTurn().children.size(); ++at) {
    if (!lyra::runtime::ClaimPortConnection(
            CurrentRuntime(), InTurn().children[at], kPort)) {
      continue;
    }
    if (at + 1 < InTurn().children.size()) {
      std::ignore = InTurn().children[at + 1]->WithPortBound(kPort);
    }
    InTurn().made.push_back(at);
  }
}

// A port asked for is connected by the scope around its instance, after the
// ports its connection passes and before any other of that scope's, each once
// however often it is asked for.
TEST(ClassDefinitionTest, APortIsConnectedOnceAfterTheOnesItsConnectionPasses) {
  static const ScopeInfo kConnectingInfo = [] {
    ScopeInfo connecting = kOwnClassScopeInfo;
    connecting.bind_child_ports = &ConnectInTurn;
    return connecting;
  }();
  static const ObjectDefinition kConnecting = [] {
    ObjectDefinition connecting = ScopeClass(nullptr);
    connecting.scope = &kConnectingInfo;
    return connecting;
  }();
  const lyra::runtime::Runtime run;
  const auto around = PlacedScope(nullptr, Segment("u"), &kConnecting);
  InTurn() = ConnectedInTurn{};
  for (const char* name : {"a", "b", "c", "d"}) {
    InTurn().children.push_back(
        Scope::Attach(PlacedScope(around.get(), Segment(name), &kMiddle)));
  }
  Scope* asked = InTurn().children[1];
  EXPECT_EQ(asked->WithPortBound(kPort), asked);
  EXPECT_EQ(InTurn().made, (std::vector<std::size_t>{3, 2, 1}));
  EXPECT_EQ(asked->WithPortBound(kPort), asked);
  CurrentRuntime().InterfacePorts().ConnectAll(*around);
  EXPECT_EQ(asked->WithPortBound(kPort), asked);
  EXPECT_EQ(InTurn().made, (std::vector<std::size_t>{3, 2, 1, 0}));
  CurrentRuntime().InterfacePorts().DesignResolved();
  EXPECT_EQ(asked->WithPortBound(kPort), asked);
  EXPECT_EQ(InTurn().made.size(), 4U);
}

// A class extending the part every object starts with, holding something only
// its own end lets go of.
class OwnObject : public GcObject {
 public:
  explicit OwnObject(std::shared_ptr<int> held) : held_(std::move(held)) {
  }

 private:
  std::shared_ptr<int> held_;
};

const ObjectDefinition kOwnObject{
    .base = nullptr,
    .scope = nullptr,
    .class_object = nullptr,
    .create = nullptr,
    .end = &EndObjectOf<OwnObject>,
    .interfaces = {},
    .methods = nullptr,
    .summaries = {},
    .run_time_class_offset = 0,
    .static_property_offsets = {},
    .link = nullptr,
    .prepare = nullptr,
    .initialize = nullptr,
    .activate = nullptr};

// A value the program built with `new` is handed, constructed, to the handle
// that owns it, which reaches it at the address it was made at and ends it as
// its class's definition says when the last reference goes. A handle naming no
// value reaches nothing, which is the design's failure (LRM 8.4).
TEST(ClassDefinitionTest, AnAdoptedObjectIsReachedAndEndedAsItWasBuilt) {
  const auto held = std::make_shared<int>(0);
  auto built = std::make_unique<OwnObject>(held);
  built->definition = &kOwnObject;
  void* const address = static_cast<GcObject*>(built.get());
  ObjectRef object = AdoptObject(built.release());
  EXPECT_EQ(object.Object<GcObject>(kWrittenAt), address);
  EXPECT_THROW(
      std::ignore = ObjectRef{}.Object<GcObject>(kWrittenAt), SimulationError);
  EXPECT_EQ(held.use_count(), 2);
  object = ObjectRef{};
  EXPECT_EQ(held.use_count(), 1);
}

}  // namespace

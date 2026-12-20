#pragma once

#include <compare>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/hash.hpp"
#include "lyra/base/id.hpp"
#include "lyra/base/indexed_arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/base/time.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/hir/class_decl.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/clocking_block.hpp"
#include "lyra/hir/continuous_assign.hpp"
#include "lyra/hir/covergroup.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/derived_part.hpp"
#include "lyra/hir/derived_position_id.hpp"
#include "lyra/hir/described_data_object.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/foreign_export.hpp"
#include "lyra/hir/foreign_import_id.hpp"
#include "lyra/hir/gate_instance.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_scope_ref.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_hops.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/port_direction.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::hir {

struct StructuralScope;

struct InterfacePortIdTag {
  static constexpr bool kStableWithinBody = true;
};
using InterfacePortId = base::Id<InterfacePortIdTag>;

// What one element of a route names: an instance a scope of this unit
// declares, an interface port of a scope on the path (LRM 25.3) -- a borrowed
// reference the parent bound during elaboration, past which everything belongs
// to the unit the port names -- or something a scope published.
using StepTarget =
    std::variant<InstanceMemberId, InterfacePortId, PublishedScopeRef>;

using PathStep = PathElement<StepTarget>;

// An element naming a child of this unit, or something another unit
// published, as an element of a route.
template <typename Names>
[[nodiscard]] auto AsPathStep(PathElement<Names> step) -> PathStep {
  return PathStep{
      .names = StepTarget{std::move(step.names)},
      .selects = std::move(step.selects)};
}

// Where a route starts. `InUnitBase` anchors at a structural scope of this
// unit, `hops` typed parent edges out from the referrer (0 being the
// referrer's own scope); above the referrer's own scope, the route stands on
// what that scope published.
struct InUnitBase {
  StructuralHops hops;

  auto operator==(const InUnitBase&) const -> bool = default;
};

// How many scopes of one class a search upward passes before it lands in one.
struct ScopesPassed {
  std::uint32_t value = 0;

  auto operator<=>(const ScopesPassed&) const -> std::strong_ordering = default;
};

// The route leaves the referrer's instance and starts at an enclosing scope of
// the class `scope_class` records: of the scopes enclosing the referrer that
// are of that class, an instance or a generate block, the one past the first
// `passed` of them, or past the topmost of them a top-level instance of it --
// the scope a name searched upward lands in (LRM 23.8), or the top-level
// instance a path from the top names (LRM 23.6). Which scope that is depends on
// where the referrer's instance stands, so the class is what the route states
// and the scope is found where it resolves. The search passes a scope of the
// class it lands in where a design element holds an instance of itself under a
// generate (LRM 27.2), since the name it looks for is an instance's and every
// such scope is of one class.
struct EnclosingScopeBase {
  ScopeClassId scope_class;
  ScopesPassed passed;

  auto operator==(const EnclosingScopeBase&) const -> bool = default;
};

using RouteBase = std::variant<InUnitBase, EnclosingScopeBase>;

// What a route ends at, grouped by the use the name is put to, since the use
// decides what the name may reach. Within a use, the end is named in one of
// two ways: by this unit's own declaration, or by the position another unit's
// signature gave it.
//
// A value ends at data: a data object of the reader's own scope -- one the
// scope declares, or a static variable one of its bodies writes in a block or
// a subroutine the hierarchical path names (LRM 23.9), every such scope between
// being where the source wrote it rather than a step of its own, so the leaf
// identity fixes the whole procedural descent. A leaf in another unit is named
// against that unit's signature instead, which published every such
// declaration. Each states the storage its target holds and the data type
// behind it, because no consumer below can recover either: the declaration is
// in a scope the route walks to rather than one the reader can index.
struct StructuralDataObjectLeaf {
  StructuralDataObjectId object;
  PublishedStorage storage;
  TypeId type;

  auto operator==(const StructuralDataObjectLeaf&) const -> bool = default;
};

// The cell a covergroup the scope declares keeps for its type, which the
// beginning or end of a block it is sampled at tells every instance of the
// covergroup this instance of the scope holds (LRM 19.3, 6.22).
struct CovergroupBlockEvent {
  CovergroupId covergroup;

  auto operator==(const CovergroupBlockEvent&) const -> bool = default;
};

// A declaration a scope published, named the way the scope that holds it names
// it. Which arena it lives in is what says how its storage is built: a data
// object -- one the scope declares, or a static variable one of its bodies
// writes (LRM 6.21) -- owns a cell the scope installs, and so does the event a
// covergroup it declares keeps for its type, an instance member stands for an
// object the scope builds and owns, and an interface port stands for one the
// scope neither owns nor builds. The last two publish the same thing -- a
// borrowed pointer to another unit's object -- and differ only in what this
// scope does with it.
using PublishedDecl = std::variant<
    StructuralDataObjectId, CovergroupBlockEvent, InstanceMemberId,
    InterfacePortId>;

// A callable a scope published: a subroutine of the scope, or what lands the
// drives of an output of a clocking block it declares, which no subroutine the
// source wrote is (LRM 14.16).
using PublishedCallableDecl =
    std::variant<StructuralSubroutineId, ClockingOutputLanding>;

// What a scope published: `signature` is the class the unit's signature states
// for it, in this unit's own types, which is what the scope's published class
// is laid out from on this side and every referrer's side alike; and each of
// its entries is the scope's own declaration, keyed by its position there. The
// subroutines are the class's methods.
//
// The signature's class path is the one a referrer reaches the class by.
// Several scopes of a unit may state one class: the block instances of one
// application of a generate block are objects of one class (LRM 27.3), and
// those whose HIR differs are that class realized by several block bodies.
struct ScopePublication {
  // The class this scope is published as, which every scope published under
  // the same path is.
  ScopeClassId scope_class;
  ScopeClassSignature signature;
  base::Translation<PublishedMemberId, PublishedDecl> members;
  base::Translation<PublishedLoopId, GenerateId> loops;
  base::Translation<PublishedChoiceId, GenerateId> choices;
  base::Translation<PublishedDisableTargetId, ProceduralScopeId>
      disable_targets;
  base::Translation<PublishedCallableId, PublishedCallableDecl> callables;

  auto operator==(const ScopePublication&) const -> bool = default;
};

// The route ends at a member a scope published -- one of another unit, or any
// scope of this one other than the reader's own -- at the position its unit's
// signature gave it.
// The name was resolved where this unit compiles, so a renamed member fails
// there rather than while the design elaborates.
struct PublishedMemberLeaf {
  ScopeClassId scope_class;
  PublishedMemberId member;
  PublishedStorage storage;
  TypeId type;

  auto operator==(const PublishedMemberLeaf&) const -> bool = default;
};

using DataLeaf = std::variant<StructuralDataObjectLeaf, PublishedMemberLeaf>;

// A cell of the storage the declaring unit says a data end is, holding a value
// of `type`.
struct DataCell {
  PublishedStorage storage;
  TypeId type;
};

[[nodiscard]] inline auto CellOf(const DataLeaf& leaf) -> DataCell {
  return std::visit(
      Overloaded{
          [](const StructuralDataObjectLeaf& l) {
            return DataCell{.storage = l.storage, .type = l.type};
          },
          [](const PublishedMemberLeaf& l) {
            return DataCell{.storage = l.storage, .type = l.type};
          }},
      leaf);
}

// The object a call is made on ends at the object the steps land on rather
// than at storage inside it, and so does a connection to an interface port,
// which names a scope and not a value (LRM 25.3).
struct ScopeLeaf {
  TypeId type;

  auto operator==(const ScopeLeaf&) const -> bool = default;
};

// The route ends at what a `disable` naming a block or task terminates (LRM
// 9.6.2), declared in the reader's own structural scope, whose registry the
// scope's identity indexes, so the procedural scopes between it and that scope
// are where the target sits rather than steps of their own -- the same reading
// a static declared in one of them takes.
struct DisableTargetLeaf {
  ProceduralScopeId scope;

  auto operator==(const DisableTargetLeaf&) const -> bool = default;
};

// The route ends at the same thing in a scope another unit published, at the
// position its signature gave that disable target among the scope's own.
struct PublishedDisableTargetLeaf {
  ScopeClassId scope_class;
  PublishedDisableTargetId target;

  auto operator==(const PublishedDisableTargetLeaf&) const -> bool = default;
};

using DisableLeaf = std::variant<DisableTargetLeaf, PublishedDisableTargetLeaf>;

// What a route ends at, as a hash of what tells two ends apart.
[[nodiscard]] inline auto HashOf(const DataLeaf& leaf) -> std::size_t {
  std::size_t seed = leaf.index();
  std::visit(
      Overloaded{
          [&](const StructuralDataObjectLeaf& l) {
            base::HashCombine(seed, l.object.value);
          },
          [&](const PublishedMemberLeaf& l) {
            base::HashCombine(seed, l.scope_class.value);
            base::HashCombine(seed, l.member.value);
          }},
      leaf);
  return seed;
}

[[nodiscard]] inline auto HashOf(const ScopeLeaf& leaf) -> std::size_t {
  return leaf.type.value;
}

[[nodiscard]] inline auto HashOf(const DisableLeaf& leaf) -> std::size_t {
  std::size_t seed = leaf.index();
  std::visit(
      Overloaded{
          [&](const DisableTargetLeaf& l) {
            base::HashCombine(seed, l.scope.value);
          },
          [&](const PublishedDisableTargetLeaf& l) {
            base::HashCombine(seed, l.scope_class.value);
            base::HashCombine(seed, l.target.value);
          }},
      leaf);
  return seed;
}

// Where a route starts, as a hash of what tells two starts apart.
[[nodiscard]] inline auto HashOf(const RouteBase& start) -> std::size_t {
  std::size_t seed = start.index();
  std::visit(
      Overloaded{
          [&](const InUnitBase& b) { base::HashCombine(seed, b.hops.value); },
          [&](const EnclosingScopeBase& b) {
            base::HashCombine(seed, b.scope_class.value);
            base::HashCombine(seed, b.passed.value);
          }},
      start);
  return seed;
}

// What a path element names on a published scope class, as a hash of what
// tells two apart.
[[nodiscard]] inline auto HashOf(const PublishedScopeRef& ref) -> std::size_t {
  std::size_t seed = ref.index();
  std::visit(
      Overloaded{
          [&](const PublishedMemberRef& r) {
            base::HashCombine(seed, r.scope_class.value);
            base::HashCombine(seed, r.member.value);
          },
          [&](const PublishedGenerateLoopRef& r) {
            base::HashCombine(seed, r.scope_class.value);
            base::HashCombine(seed, r.loop.value);
            base::HashCombine(seed, r.position.value);
            base::HashCombine(seed, r.result_class.value);
          },
          [&](const PublishedGenerateBlockRef& r) {
            base::HashCombine(seed, r.scope_class.value);
            base::HashCombine(seed, r.choice.value);
            base::HashCombine(seed, r.result_class.value);
          }},
      ref);
  return seed;
}

// What one element of a route names, as a hash of what tells two apart.
[[nodiscard]] inline auto HashOf(const StepTarget& target) -> std::size_t {
  std::size_t seed = target.index();
  std::visit(
      Overloaded{
          [&](const InstanceMemberId& id) {
            base::HashCombine(seed, id.value);
          },
          [&](const InterfacePortId& id) { base::HashCombine(seed, id.value); },
          [&](const PublishedScopeRef& ref) {
            base::HashCombine(seed, HashOf(ref));
          }},
      target);
  return seed;
}

// How to navigate from a scope to what a name reaches: `base` is where
// navigation starts, `steps` carries the descent from there, and `leaf` is
// what it ends at, of the kinds the name's use allows. The path is one shape
// for every use; only the end differs. Whether the route is kept in a slot of
// its reader or walked where it is used, and when, is the lowering's decision
// and not a property of the route.
template <typename Leaf>
struct Route {
  RouteBase base;
  std::vector<PathStep> steps;
  Leaf leaf;

  auto operator==(const Route&) const -> bool = default;

  struct Hash {
    auto operator()(const Route& route) const -> std::size_t {
      std::size_t seed = HashOf(route.base);
      for (const PathStep& step : route.steps) {
        base::HashCombine(seed, HashOf(step.names));
        for (const std::uint32_t select : step.selects) {
          base::HashCombine(seed, select);
        }
      }
      base::HashCombine(seed, HashOf(route.leaf));
      return seed;
    }
  };
};

using ValueRoute = Route<DataLeaf>;
using ObjectRoute = Route<ScopeLeaf>;
using DisableTargetRoute = Route<DisableLeaf>;

// The routes one scope's names take to ends of one kind. Two walks that
// navigate the same way to the same end are one, and are kept once; two that
// reach it differently are two, and the walk is what says which. An object
// reached through a port and the same object named hierarchically coincide only
// in the instance being lowered -- the port reaches whatever it was bound to,
// the name reaches what it names -- so sharing one between them would make the
// second follow the first's binding.
template <typename Leaf, typename Id>
using RouteTable = base::Interner<Route<Leaf>, Id, typename Route<Leaf>::Hash>;

// How a scope reaches what a name a view defines as storage stands for (LRM
// 25.5.4): the name, by where the interface published it, and one route per
// part, in the order the interface published the parts, since a route ends at
// one thing and the name may join several.
struct ViewPlaceRoute {
  ScopeClassId scope_class;
  PublishedViewNameId name;
  std::vector<RoutedValueRef> parts;

  auto operator==(const ViewPlaceRoute&) const -> bool = default;

  struct Hash {
    auto operator()(const ViewPlaceRoute& route) const -> std::size_t {
      std::size_t seed = route.scope_class.value;
      base::HashCombine(seed, route.name.modport.value);
      base::HashCombine(seed, route.name.port.value);
      for (const RoutedValueRef& part : route.parts) {
        base::HashCombine(seed, part.id.value);
      }
      return seed;
    }
  };
};

// How a scope reaches a name a view offers as a value: the name, and the route
// to the object its value is computed on.
struct ViewValueRoute {
  ScopeClassId scope_class;
  PublishedViewNameId name;
  RoutedObjectRef object;

  auto operator==(const ViewValueRoute&) const -> bool = default;

  struct Hash {
    auto operator()(const ViewValueRoute& route) const -> std::size_t {
      std::size_t seed = route.scope_class.value;
      base::HashCombine(seed, route.name.modport.value);
      base::HashCombine(seed, route.name.port.value);
      base::HashCombine(seed, route.object.id.value);
      return seed;
    }
  };
};

// Every walk one scope's names take, gathered while its bodies are lowered and
// handed to the scope whole, a table per use a name is put to; and the
// run-time classes those bodies name (LRM 6.22, 8.25), each loaded once the
// routes it reaches its instances by are bound, and kept by the scope.
struct ScopeRoutes {
  RouteTable<DataLeaf, RoutedValueRefId> values;
  base::Interner<ViewPlaceRoute, RoutedViewPlaceRefId, ViewPlaceRoute::Hash>
      view_places;
  base::Interner<ViewValueRoute, RoutedViewValueRefId, ViewValueRoute::Hash>
      view_values;
  RouteTable<ScopeLeaf, RoutedObjectRefId> objects;
  RouteTable<DisableLeaf, RoutedDisableTargetRefId> disable_targets;
  base::Interner<
      ScopeRunTimeClassSlot, RunTimeClassSlotId, ScopeRunTimeClassSlot::Hash>
      run_time_classes;

  auto operator==(const ScopeRoutes&) const -> bool = default;
};

using ConcurrentAssertionId = base::Id<struct ConcurrentAssertionIdTag>;

// A concurrent assertion whose enabling condition is 1: an attempt begins at
// every tick of its clock, for the whole of the run, and nothing has to be true
// besides (LRM 16.14.5, and Annex F's top-level definition, where the enabling
// condition is what separates this from the same assertion written in a
// procedure). Having no condition to record, it has no position to record it
// at, which is why it is a declaration here rather than a statement.
//
// `action` is the body the statements an outcome selects live in, which such an
// assertion owns because no procedure encloses it.
//
// `standing_scope` is the scope the assertion itself stands in: the block a
// statement label named (LRM 9.3.5) where the source wrote one, and the action
// body's root where it did not. Every other scope in a body is named by the
// body that roots it or by the statement that opens it; an assertion is
// neither, so it names its own. Its action blocks and its default report stand
// in that scope, so they print and report its name (LRM 20.10, 21.2.1.5).
struct ConcurrentAssertionDecl {
  source::SpanId span;
  ConcurrentAssertion assertion;
  ProceduralBody action;
  ProceduralScopeId standing_scope;

  auto operator==(const ConcurrentAssertionDecl&) const -> bool = default;
};

// What an instantiation says of one parameter of the instance (LRM 23.10.2):
// the value it assigned -- the expression this scope wrote, evaluated where the
// object is built, or the constant a value given elsewhere settled to (LRM
// 23.10.1, 33.4.3) -- or none, where it wrote nothing for the parameter or
// wrote it with empty parentheses, which leaves the parameter to the default
// its declaration states (LRM 23.10.2.2). The default is the child's own
// expression, evaluated where the child declares it. `type` is the one the
// child's unit published for the parameter, which its object entry takes the
// value as.
struct ParameterValueAssignment {
  TypeId type;
  std::optional<ExprId> value;

  auto operator==(const ParameterValueAssignment&) const -> bool = default;
};

// One way the objects of an instance declaration are built: what each
// instantiation says of each parameter the instantiated unit takes at
// construction, in the order the unit declares them. Which unit and which
// specialization of it is made there is the object's construction, and what
// is made is held as the scope every object of the design is, so the
// declaration names no class of it.
struct InstanceAlternative {
  std::vector<ParameterValueAssignment> assignments;

  auto operator==(const InstanceAlternative&) const -> bool = default;
};

// A child built from another compilation unit, under the name a hierarchical
// name writes for it (LRM 23.6): the identifier as it stands, or escaped where
// such a name has to escape it, and the kind of design element the
// instantiation instantiates (LRM 23.3.2, 24.3, 25.3). `array_dims` is empty
// for a scalar instance and holds the range each dimension declares, outermost
// first, for an instance array (`Child c[2][3:5]` is `{[0:1], [3:5]}`). The
// range is how many elements a dimension has and which index selects each, the
// element at a position being the one that many above the range's lowest index.
//
// Every element of an array takes what its instantiation wrote (LRM 23.3.2),
// so its elements differ only where something written elsewhere reached one of
// them. `alternatives` are the distinct ways its objects are built and `taken`
// says which each object is, one entry per object in row-major order: objects
// handed their values alike share one alternative, whichever unit each is.
struct InstanceMemberDecl {
  std::string instance_name;
  DesignElementKind instantiated = DesignElementKind::kModule;
  std::vector<UnpackedRange> array_dims;
  std::vector<InstanceAlternative> alternatives;
  std::vector<std::uint32_t> taken;

  auto operator==(const InstanceMemberDecl&) const -> bool = default;
};

// An interface port's internal name (LRM 25.3). The scope names instances of
// another unit that it neither owns nor builds; the parent binds them during
// elaboration, the way it binds a `ref` port's internal name to the connected
// variable. `array_dims` is empty for a port standing for one instance and
// holds the range each dimension declares, outermost first, for a port
// carrying one: the port is one member however many instances it stands for,
// holding a handle on each.
struct InterfacePortDecl {
  std::string name;
  std::vector<UnpackedRange> array_dims;

  auto operator==(const InterfacePortDecl&) const -> bool = default;
};

// How the child port is reached. A port carrying a value across the boundary is
// a continuous assignment into or out of the child's member, so it holds a
// value reference to that member (`cell`), whose target -- a net, a variable,
// or the member a variable a continuous assignment drives is read and written
// through -- the reference itself carries. A `ref` port is bound to storage
// this scope names, so it holds only the route to the child's reference member
// -- no reference of its own, since binding needs no simulation-time reach (LRM
// 23.3.3.2).
struct PortCellEndpoint {
  ExprId cell;

  auto operator==(const PortCellEndpoint&) const -> bool = default;
};
using PortEndpoint = std::variant<PortCellEndpoint, ValueRoute>;

using PortConnectionId = base::Id<struct PortConnectionIdTag>;

// An input an instance leaves unconnected (LRM 23.3.2), with the pull the
// child's definition gives it (LRM 22.9). With none, it holds what an
// unconnected input of its kind holds: a variable its data type's default
// initial value (LRM 23.3.3.2), a net high impedance (LRM 23.3.3.3). With one,
// it holds what a pull source of that value places on each of its bits, at pull
// strength where it is a net (LRM 28.10).
struct LeftUnconnected {
  support::UnconnectedDrive pull = support::UnconnectedDrive::kNone;

  auto operator==(const LeftUnconnected&) const -> bool = default;
};

// A connection carrying data across the boundary (LRM 23.3.3). `endpoint`
// reaches the child's port member; `peer` is the parent-side connected
// expression, or, only for an input, what it receives left unconnected;
// `sensitivity` is the read set the implied continuous assignment waits on
// (the peer's reads for an input port, the child port for an output port;
// empty for a `ref` port), and `writes` the parts it writes (the part of the
// child's member the port stands for, for an input port; the peer's, for an
// output port). HIR holds it verbatim and HIR-to-MIR realizes it.
//
// A bidirectional port is not one of these, nor is an input or an output that
// merges the nets it connects (LRM 23.3.3.7). Nothing crosses either in any
// direction, so it has no source, no sink and nothing to wait on; what it
// states is a join.
struct DataPortConnection {
  support::PortDirection direction;
  PortEndpoint endpoint;
  std::variant<ExprId, LeftUnconnected> peer;
  std::vector<StaticPrefix> sensitivity;
  std::vector<StaticPrefix> writes;

  auto operator==(const DataPortConnection&) const -> bool = default;
};

// A connection binding a child's interface port to the interface instances it
// names (LRM 25.3). No value crosses in either direction, so there is nothing
// to drive and nothing to wait on: `endpoint` reaches the child's port member
// and each of `peers` reaches one instance bound there, each bound once, the
// way a `ref` port's alias is. A port carrying a range is bound to as many
// instances as it stands for, in the order its coordinates count them (LRM
// 23.3.3.5); a port standing for one has one peer, which is the no-dimension
// case of the same list rather than a shape of its own.
struct InterfacePortConnection {
  ValueRoute endpoint;
  std::vector<ObjectRoute> peers;

  auto operator==(const InterfacePortConnection&) const -> bool = default;
};

// One connection of the instance `instance` names, as this scope reaches it --
// the element of an instance array included (LRM 23.3.3, 23.3.3.5).
struct PortConnection {
  source::SpanId span;
  OwnedChildStep instance;
  std::variant<DataPortConnection, InterfacePortConnection> kind;

  auto operator==(const PortConnection&) const -> bool = default;
};

// One side of a join: the part of a net each of its operands names -- the net
// whole, or a constant select of it -- most significant first. A side naming
// one whole net has one operand, and a concatenation names each of its
// operands (LRM 10.11 `net_lvalue`). A select's index may be a value each
// construction is given, so a part is stated as the select rather than as the
// positions one construction settles it to, and every position of it takes
// part, as many as its type numbers (LRM 6.7.1).
using NetSide = std::vector<ExprId>;

// The sides one construct states are the same physical nets (LRM 23.3.3.7,
// 10.11), each named once, in the order the source lists them. Every side
// covers the same number of positions, and the sides are laid over each other
// position-wise from the most significant end, so which positions of one net
// meet which of another follows from the sides.
//
// Nothing is driven, read, or waited on: a port connection merging the nets on
// its two sides, the actual and the port (LRM 23.3.3.7) -- an `inout`, or an
// input or an output whose two sides are nets of one width and one net type --
// and an `alias` (LRM 10.11), which lists two sides or more, both state which
// positions resolve together and state no direction, so one construct
// spelling covers both.
struct NetJoin {
  source::SpanId span;
  std::vector<NetSide> sides;

  auto operator==(const NetJoin&) const -> bool = default;
};

// A block a generate construct declares, as the scope declaring the construct
// names it: the name the source gave it, or where it gave none the one LRM
// 27.6 makes from the construct's number, which marks it implicitly named
// (LRM 37.85), each as a hierarchical name writes it.
struct GenerateBlockName {
  std::string name;
  bool implicitly_named = false;

  auto operator==(const GenerateBlockName&) const -> bool = default;
};

// One block that no loop and no conditional produced (LRM 27.3), built once.
struct SingleBlock {
  GenerateBlockName declared;

  auto operator==(const SingleBlock&) const -> bool = default;
};

// A loop the construction runs, building a block at every index it counts out
// (LRM 27.4). How many blocks there are is what running the loop says, so
// nothing here follows that count, and a loop that counted none states the
// same loop and no body.
//
// `variable` is the loop's index, declared by the scope holding the generate,
// and the three expressions are the loop's own: where the index starts,
// whether a block stands at it, and how it reaches the next one. The first two
// are values the loop reads; the step is written for its effect on the index
// and its own value is discarded, the same way a loop written among statements
// states its step. `index` is what each construction hands the block, the
// index it stands at, evaluated where the index then stands (LRM 27.4). Which
// body each block it counts out is, is its object's construction data.
struct BlocksRepeat {
  // The loop's own name, which every block it counts out bears with its
  // index (LRM 27.4, 27.6).
  GenerateBlockName declared;
  StructuralDataObjectId variable;
  ExprId initial;
  ExprId condition;
  ExprId step;
  ExprId index;

  auto operator==(const BlocksRepeat&) const -> bool = default;
};

struct SelectionChoiceIdTag {
  static constexpr bool kStableWithinBody = true;
};
using SelectionChoiceId = base::Id<SelectionChoiceIdTag>;

// Nothing stands on this side: an `if` the source gave no `else`, or a `case`
// it gave no `default`.
struct NothingStands {
  auto operator==(const NothingStands&) const -> bool = default;
};

// One of the construct's alternatives stands here, at the position the source
// wrote it.
struct AlternativeStands {
  std::uint32_t position = 0;

  auto operator==(const AlternativeStands&) const -> bool = default;
};

// What stands on one side of a choice. A conditional the source wrote inside
// another's selected side belongs to the outer construct (LRM 27.5), which is
// what a branch leading to a further choice is.
using SelectionBranch =
    std::variant<NothingStands, AlternativeStands, SelectionChoiceId>;

// An `if`: the condition, and what stands on each side of it. An `else` is not
// a condition of its own, so nothing here spells a negation and whatever tests
// it says how.
struct ChoiceOnCondition {
  ExprId condition;
  SelectionBranch holds;
  SelectionBranch fails;

  auto operator==(const ChoiceOnCondition&) const -> bool = default;
};

// One item of a `case`: the labels the source wrote for it, and what stands
// where the selector matches one of them. A comparison against a label
// succeeds only where every bit matches exactly, `x` and `z` included.
struct LabeledItem {
  std::vector<ExprId> labels;
  SelectionBranch stands;

  auto operator==(const LabeledItem&) const -> bool = default;
};

// A `case`: the expression it selects on, its items in the order the source
// wrote them, and what stands where no item matched. The order is the whole of
// what LRM 12.5 says about the search -- it stops at the first match, so an
// item is reached only once every item before it has failed and the `default`
// only once all of them have. Keeping the items in that order is what lets each
// state its own labels and nothing else.
struct ChoiceOnLabel {
  ExprId selector;
  std::vector<LabeledItem> items;
  SelectionBranch otherwise;

  auto operator==(const ChoiceOnLabel&) const -> bool = default;
};

// One conditional generate construct the source wrote, which selects at most
// one of the branches leading out of it.
using SelectionChoice = std::variant<ChoiceOnCondition, ChoiceOnLabel>;

// A conditional generate selects at most one block from a set of alternative
// blocks (LRM 27.5). What selects it is an expression, so where that
// expression reads a value the construction supplies -- a loop's index -- two
// indices select different alternatives of the same construct, and the
// construct states every alternative the source wrote rather than the one its
// own index selected.
//
// The choices are held as the source nested them, each condition stated once,
// because that is what an alternative standing under several of them costs
// nothing to say. `root` is the outermost, and a branch reaching a further
// choice is a conditional the source wrote inside the selected side of the one
// that reached it.
struct BlocksChoose {
  base::Arena<SelectionChoice, SelectionChoiceId> choices;
  SelectionChoiceId root;
  // Each alternative the source wrote, at the position it stands, whether or
  // not an object selects it. Which body the one an object selects is, is
  // that object's construction data.
  std::vector<GenerateBlockName> alternatives;

  auto operator==(const BlocksChoose&) const -> bool = default;
};

// The lowered form of every generate construct (LRM 27): how its blocks are
// counted out or chosen, as the source wrote it. What each block is, is no
// part of the scope holding the construct: the bodies are the unit's, and
// which one each object builds is that object's construction data.
struct Generate {
  std::variant<SingleBlock, BlocksRepeat, BlocksChoose> counting;

  auto operator==(const Generate&) const -> bool = default;
};

// A class a scope replicates, with the code this scope compiles for it. What
// the class declares is the unit's, one answer wherever its text was
// elaborated, since that is what every referrer compiles against; what its
// operations do is the code of the scope declaring it, compiled from that
// scope's own copy of the text (LRM 8.25), so two bodies of one scope differing
// only there are two bodies.
struct ReplicatedClass {
  ClassId id;
  ClassDecl code;

  auto operator==(const ReplicatedClass&) const -> bool = default;
};

// Where a replicated class stands among those its scope replicates.
using ReplicatedClassId = base::Id<struct ReplicatedClassIdTag>;

using ReplicatedClasses =
    base::IndexedArena<ReplicatedClass, ReplicatedClassId, base::ById<ClassId>>;

// A covergroup a scope replicates, with the code this scope compiles for it,
// as a class is.
struct ReplicatedCovergroup {
  CovergroupId id;
  CovergroupDecl code;

  auto operator==(const ReplicatedCovergroup&) const -> bool = default;
};

// Where a replicated covergroup stands among those its scope replicates.
using ReplicatedCovergroupId = base::Id<struct ReplicatedCovergroupIdTag>;

using ReplicatedCovergroups = base::IndexedArena<
    ReplicatedCovergroup, ReplicatedCovergroupId, base::ById<CovergroupId>>;

// A subroutine this scope defines for an interface instance it reaches (LRM
// 25.7): which of this scope's subroutines is the definition, the object of the
// interface it is defined for, the class that object is, and which of the
// subroutines that class leaves to a connected module it defines. The scope
// hands its definition to that object once the object is reachable, and a call
// on the interface's subroutine runs it.
struct ExternDefinition {
  StructuralSubroutineId definition;
  RoutedObjectRef target;
  ScopeClassId scope_class;
  PublishedExternId of;

  auto operator==(const ExternDefinition&) const -> bool = default;
};

struct StructuralScope {
  // Where the source declares the scope: the design element an instance is of,
  // the package, or the generate block. The code built for the scope as a whole
  // -- what constructs its object, and what runs once it is built -- was
  // written nowhere of its own, and is reported there.
  source::SpanId span;
  // The time unit and precision in force in the scope: its own, the one it
  // inherits, or the default where the source states none (LRM 3.14.2.3).
  TimeResolution time_resolution;
  // Whether the source states them rather than leaving the scope to the
  // default; only a stated one takes part in the design's global precision
  // (LRM 3.14.3).
  bool time_resolution_stated = false;
  base::Registry<StructuralDataObjectDecl, StructuralDataObjectId>
      structural_data_objects;
  // What this scope published. Every scope a name can step into publishes --
  // a unit's instance and each generate block inside it (LRM 23.6) -- and a
  // namespace unit's root scope, which no name steps into, publishes nothing.
  std::optional<ScopePublication> published;
  base::Arena<Expr, ExprId> exprs;
  base::Arena<Pattern, PatternId> patterns;
  base::Registry<Process, ProcessId> processes;
  base::Arena<ContinuousAssign, ContinuousAssignId> continuous_assigns;
  base::Arena<GateInstance, GateInstanceId> gate_instances;
  base::Registry<Generate, GenerateId> generates;
  base::Registry<InstanceMemberDecl, InstanceMemberId> instance_members;
  base::Registry<InterfacePortDecl, InterfacePortId> interface_ports;
  base::Arena<PortConnection, PortConnectionId> port_connections;
  // The positions of nets this scope's constructs place in one resolution. A
  // plain list rather than an arena because nothing names one: no reference
  // reaches a join, and what it states is already complete when it is recorded.
  std::vector<NetJoin> net_joins;
  ScopeRoutes routes;
  // The cells something in this scope reads a sampled value of (LRM 16.5.1),
  // each named the way an event control names the cell it watches -- so one
  // reached across an instance boundary is carried by its route like any other.
  // A cell answers for a sampled value only once armed, and arming installs its
  // default sampled value, so it happens once every variable initializer in the
  // design has run. What is armed is the whole cell, whatever part of it a read
  // selects.
  std::vector<ValueTarget> sampled_cells;
  // The clocking blocks this scope declares (LRM 14.3). What samples their
  // inputs and carries their drives is no statement the source wrote, so it is
  // built a layer down from these.
  base::Registry<ClockingBlockDecl, ClockingBlockId> clocking_blocks;
  // The concurrent assertions this scope declares. They are an arena rather
  // than a registry because nothing names one before it exists: no reference
  // reaches an assertion, and what starts its attempts is the clocking event.
  base::Arena<ConcurrentAssertionDecl, ConcurrentAssertionId>
      concurrent_assertions;
  // Body-bearing SV subroutines only. A bodyless DPI-C import never enters this
  // arena; the unit owns it, because its foreign symbol is program-global and
  // belongs to no scope (LRM 35.4).
  base::Registry<SubroutineDecl, StructuralSubroutineId> structural_subroutines;
  // The classes this scope declares (LRM 23.9 lists a class among the elements
  // that define a scope, and LRM 6.22 makes one declared here a type of the
  // instance), each specialization of a generic it declares among them (LRM
  // 8.25). Their bodies stand in this scope and reach it as the first instance
  // their run-time class is applied to. Every class declared in a scope the
  // body's construction built is named by one of its scopes, the namespace
  // unit's root scope included, with the code that body compiled; one declared
  // in a block the construction did not build (LRM 27.5) is named by none of
  // them and has no code in the body.
  ReplicatedClasses replicated_classes;
  // The classes the scope declares (LRM 8.3), each by the name it declares as a
  // hierarchical name writes it (LRM 23.6), whether or not any code of it was
  // built here: a parameterized class is one declaration however many of its
  // specializations the design uses (LRM 8.25).
  std::vector<std::string> declared_classes;
  // The subroutines the scope declares by `import "DPI-C"` (LRM 35.5.4), each
  // a task or a function of the scope as much as one written with a body (LRM
  // 37.41 detail 6), by the unit's entry for it.
  std::vector<ForeignImportId> declared_imports;
  // The covergroups that are types of this scope's instance in the same sense
  // (LRM 19.3), a class's embedded ones among them (LRM 19.4): each is made
  // into a class replicated with this scope, and one declared in a block the
  // construction did not build is named by none.
  ReplicatedCovergroups replicated_covergroups;
  std::vector<ForeignExportDecl> foreign_exports;
  std::vector<ExternDefinition> extern_definitions;
  // Every scope's identity is minted before any body is lowered, so a `disable`
  // naming one (LRM 9.6.2) -- possibly from another process lowered first --
  // carries a stable typed id rather than a name it would have to resolve
  // later. That is what the declare-then-define gap buys: the id exists up
  // front and the body pass fills the contents when it reaches the scope.
  base::Registry<ProceduralScopeDecl, ProceduralScopeId> procedural_scopes;
  // What a reader reaching the design by name finds this scope declares -- a
  // value dump (LRM 21.7.1.2) and an application of VPI (LRM 37.28) among
  // them: its data objects, its type parameters, its defparams, and the
  // parameters its instantiations assign. The scopes inside this one describe
  // their own.
  std::vector<DescribedDataObject> described;
  std::vector<DescribedTypeParameter> described_type_parameters;
  std::vector<DescribedDefParam> described_def_params;
  std::vector<DescribedParamAssign> described_param_assigns;
  // How many values each object of the scope is constructed with that its
  // code reads as an elaboration constant; each object's own are its
  // construction's.
  std::uint32_t elaboration_constant_count = 0;
  // The parts its code names whose numbers differ between its objects, each by
  // the selects naming it and the indices those read from what the object is
  // constructed with, and the numbers of them that differ. Each object reads
  // each index once, as the expression here reads it, and computes the numbers
  // once as it is built, holding them for as long as it lives (LRM 11.5.3: the
  // indices of a static prefix are constants). Equal indices are one, and so
  // are equal parts and equal numbers.
  base::Arena<ExprId, PerObjectIndexId> per_object_indices;
  base::Arena<DerivedPart, DerivedPartId> derived_parts;
  base::Arena<DerivedPosition, DerivedPositionId> derived_positions;

  // The arenas holding every tree this scope's expressions name: its patterns
  // alone, since no property, sequence or constraint is written in a scope.
  [[nodiscard]] auto Trees() const -> TreeArenas {
    return TreeArenas{
        .patterns = &patterns,
        .properties = std::nullopt,
        .constraints = nullptr};
  }

  // What the scope published, for a scope of a unit rooting an object, which
  // is every scope but a namespace unit's root.
  [[nodiscard]] auto Publication() const -> const ScopePublication& {
    if (!published.has_value()) {
      throw InternalError(
          "hir::StructuralScope::Publication: a namespace unit's root scope "
          "publishes nothing, and was read as a scope that does -- please "
          "report this as a bug");
    }
    return *published;
  }

  // Two scopes are equal when everything they state is equal. Derived rather
  // than written. A field added to any node below is compared
  // without anyone remembering to, and a field that cannot be compared breaks
  // the build rather than being silently left out -- which is the direction
  // this has to fail in, because a comparison that misses something answers
  // "the same" about two things that are not.
  auto operator==(const StructuralScope&) const -> bool = default;
};

// One body a generate block of the unit compiles to. What a construction
// passes it is stated by whatever counts the construct's blocks out: a loop's
// block receives its index (LRM 27.4), and a block has no parameter ports
// (Syntax 27-1), so any other block receives nothing.
struct BlockBody {
  StructuralScope scope;

  auto operator==(const BlockBody&) const -> bool = default;
};

// The code `scope` compiles for the class `id` it replicates.
[[nodiscard]] inline auto CodeOf(const StructuralScope& scope, ClassId id)
    -> const ClassDecl& {
  const std::optional<ReplicatedClassId> found =
      scope.replicated_classes.IdOf(id);
  if (!found.has_value()) {
    throw InternalError(
        "hir::CodeOf: the scope replicates no such class -- please report "
        "this as a bug");
  }
  return scope.replicated_classes.Get(*found).code;
}

// The code `scope` compiles for the covergroup `id` it replicates.
[[nodiscard]] inline auto CodeOf(const StructuralScope& scope, CovergroupId id)
    -> const CovergroupDecl& {
  const std::optional<ReplicatedCovergroupId> found =
      scope.replicated_covergroups.IdOf(id);
  if (!found.has_value()) {
    throw InternalError(
        "hir::CodeOf: the scope replicates no such covergroup -- please "
        "report this as a bug");
  }
  return scope.replicated_covergroups.Get(*found).code;
}

}  // namespace lyra::hir

#pragma once

#include <cstddef>
#include <cstdint>
#include <deque>
#include <expected>
#include <format>
#include <functional>
#include <map>
#include <memory>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <type_traits>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/Type.h>
#include <slang/numeric/ConstantValue.h>

#include "lyra/base/arena.hpp"
#include "lyra/base/id_range.hpp"
#include "lyra/base/indexed_arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_decl.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/clocking_block.hpp"
#include "lyra/hir/clocking_block_id.hpp"
#include "lyra/hir/clocking_event_id.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/constant_value.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/field_id.hpp"
#include "lyra/hir/fixed_name.hpp"
#include "lyra/hir/foreign_import_id.hpp"
#include "lyra/hir/lowering.hpp"
#include "lyra/hir/lowering_ref.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/namespace_values.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/pattern_id.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_clocking.hpp"
#include "lyra/hir/published_covergroup.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_scope_ref.hpp"
#include "lyra/hir/resolved_method.hpp"
#include "lyra/hir/resolved_value_id.hpp"
#include "lyra/hir/run_time_class_reference.hpp"
#include "lyra/hir/scope_class.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/signature_reads.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/stated_run_time_class.hpp"
#include "lyra/hir/static_property_id.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_hops.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_id.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/type_import.hpp"
#include "lyra/hir/unit_signature.hpp"
#include "lyra/hir/unit_signatures.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/ast_to_hir/bodies.hpp"
#include "lyra/lowering/ast_to_hir/class_methods.hpp"
#include "lyra/lowering/ast_to_hir/climb.hpp"
#include "lyra/lowering/ast_to_hir/coverage_items.hpp"
#include "lyra/lowering/ast_to_hir/coverage_library.hpp"
#include "lyra/lowering/ast_to_hir/declaration_scopes.hpp"
#include "lyra/lowering/ast_to_hir/environment.hpp"
#include "lyra/lowering/ast_to_hir/evaluator_answer.hpp"
#include "lyra/lowering/ast_to_hir/evaluator_parameter.hpp"
#include "lyra/lowering/ast_to_hir/generate_construct.hpp"
#include "lyra/lowering/ast_to_hir/named_specializations.hpp"
#include "lyra/lowering/ast_to_hir/parameter_value_source.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/sensitivity.hpp"
#include "lyra/lowering/ast_to_hir/std_classes.hpp"
#include "lyra/lowering/ast_to_hir/takeover_targets.hpp"
#include "lyra/lowering/ast_to_hir/unit_grouping.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/support/assertion_policy.hpp"
#include "lyra/support/covergroup_policy.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/force_targets.hpp"
#include "lyra/support/lowering_policy.hpp"

namespace slang::ast {
class ClockingBlockSymbol;
class Expression;
class ClassPropertySymbol;
class ClassType;
class HierarchicalReference;
class GenerateBlockArraySymbol;
class InterfacePortSymbol;
class ModportPortSymbol;
class ModportSymbol;
class PortSymbol;
class Scope;
class SignalEventControl;
class TimingControl;
class ValueSymbol;
class VariableSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

class ExprLowerer;
class StructuralScopeLowerer;
struct BuiltScope;

// What the declaration pass reserves for one clockvar of a clocking block
// (LRM 14.3): its position among the block's clockvars, the variable an input
// half samples into (LRM 14.13), and the variable inside the block holding what
// an output drives onto its signal, which every drive of it writes and its
// block lands (LRM 14.16). A variable is absent where the clockvar has no such
// half.
struct DeclaredClockvar {
  hir::ClockvarId position;
  std::optional<hir::StructuralDataObjectId> sample;
  std::optional<hir::StructuralDataObjectId> driving;
};

// What the declaration pass reserves for a clocking block (LRM 14.3): its
// identity in the scope declaring it, the event its name stands for (LRM
// 14.10), and each clockvar's parts.
struct DeclaredClocking {
  ScopeFrameId home_frame;
  hir::ClockingBlockId id;
  hir::StructuralDataObjectId block_event;
  std::unordered_map<const slang::ast::ClockVarSymbol*, DeclaredClockvar>
      clockvars;
};

struct StructuralDataObjectBinding {
  ScopeFrameId home_frame{};
  hir::StructuralDataObjectId var_id{};
};

struct SubroutineBinding {
  ScopeFrameId owner_frame{};
  hir::StructuralSubroutineId subroutine_id{};
};

// A DPI-C import call resolves to the unit's own record of the import. An
// import is a bodyless external callable, not a body-bearing structural
// subroutine, so it binds in a space of its own. The map is also what makes one
// entry per declaration: a unit that both declares an import and calls it, or
// calls one declaration from several places, interns it once.
using ForeignImportBindings = std::unordered_map<
    const slang::ast::SubroutineSymbol*, hir::ForeignImportId>;

// A block of a generate construct this unit declares, by its construct (LRM
// 27). Which body the block is, is its object's construction data, so a path
// reaches it through what the scope holding the construct published.
struct DeclaredGenerateBlock {
  hir::GenerateId generate;
};

// What a child of a scope this unit declares is, to a path element reaching
// it: an instance or instance-array member (`c.x`, `c[1].x`), or a block of a
// generate construct (`g[1].x`, `b.x`).
using DeclaredOwnedChild =
    std::variant<hir::InstanceMemberId, DeclaredGenerateBlock>;

// A component of a hierarchical path names an owned child of some scope this
// unit declares. The child's slang symbol maps to the declaring scope's
// identity for it, so the reference resolves regardless of whether it
// precedes the child in source.
struct OwnedChildBinding {
  ScopeFrameId home_frame{};
  DeclaredOwnedChild child;
};

// One procedural scope's minted identity, together with the declaration scope
// whose registry it indexes -- the one owning the body it was written in. The
// pair is what makes the identity meaningful to a reader: an id alone is a
// position in whichever registry the reader happens to hold.
//
// The owner is named by the frontend's own scope, which lives as long as the
// elaborated design and is what a reader means by the scope.
struct MintedProceduralScope {
  const slang::ast::Scope* owner = nullptr;
  hir::ProceduralScopeId scope;
};

// What one scope of this unit makes reachable to other units, as the walk
// minting the unit's identities found it: which declarations, in which order,
// and under which named blocks and subroutines (LRM 23.6, 23.9). Each list is
// in the order that walk reached its entries, and that order is the one the
// signature states and the scope's published class is laid out in. The
// signature adds names, types and storage to these entries, and the walk
// lowering the scope reads its identities off them.
//
// An entry carries the identity minted for it where the walk minted one. What
// takes its identity later -- a covergroup's block event, once the covergroup
// is interned; a named block, once its body's scopes are -- carries the front
// end's symbol until then.
struct ScopePublicationRecord {
  // A variable or net of the scope (LRM 6.5), or a static variable one of its
  // bodies writes (LRM 6.21) or a constant whose value differs between the
  // scope's objects, published as a declaration of `holder`: the
  // scope's own path, then each subroutine and block the source writes it in
  // (LRM 23.9), a block left unnamed by its position, which no name spells.
  struct DataObject {
    const slang::ast::ValueSymbol* symbol = nullptr;
    hir::StructuralDataObjectId id;
    support::DefPath holder;
  };
  // The block event of a covergroup the scope declares (LRM 19.3), whose
  // identity the covergroup is minted with.
  struct CovergroupEvent {
    const slang::ast::CovergroupType* symbol = nullptr;
  };
  // An instance the scope builds, or an array of them, with the range of each
  // dimension, outermost first; a single instance has none.
  struct Instance {
    const slang::ast::Symbol* symbol = nullptr;
    hir::InstanceMemberId id;
    std::vector<slang::ConstantRange> ranges;
  };
  // An interface port (LRM 25.3).
  struct InterfacePort {
    const slang::ast::InterfacePortSymbol* symbol = nullptr;
    hir::InterfacePortId id;
  };
  // A scope the instance is handed beside what its ports are bound to, by its
  // position among them, which no declaration of the source stands for.
  struct HandedScope {
    std::size_t position = 0;
    hir::InterfacePortId id;
    const slang::ast::Symbol* symbol = nullptr;
  };
  // A variable a clocking block holds (LRM 14.3), published as a declaration
  // of the block: an input clockvar under its own name, and under a name no
  // identifier holds (LRM 5.6.1) the block's event and the variable an output
  // drives its nets through. It holds a value of the clockvar's type, or an
  // event; `symbol` is the clockvar an input's variable is, and none for what
  // no declaration of the source is.
  struct ClockingVariable {
    std::string name;
    support::DefPath within;
    using Holds =
        std::variant<const slang::ast::ClockVarSymbol*, hir::EventType>;
    Holds holds;
    const slang::ast::Symbol* symbol = nullptr;
    hir::StructuralDataObjectId id;
  };
  using Member = std::variant<
      DataObject, CovergroupEvent, Instance, InterfacePort, HandedScope,
      ClockingVariable>;
  // Finds a member by the declaration it stands for. What no declaration of
  // the source is, a scope the instance is handed or a clocking block's event
  // or driving variable, is found by none.
  struct BySymbol {
    using Key = const slang::ast::Symbol*;
    using Hash = std::hash<Key>;
    auto operator()(const Member& member) const -> Key;
  };

  // A subroutine the source declared on the scope (LRM 13).
  struct Subroutine {
    const slang::ast::SubroutineSymbol* symbol = nullptr;
    hir::StructuralSubroutineId id;
  };
  // The subroutine evaluating a port's default (LRM 23.2.2.4).
  struct PortDefault {
    const slang::ast::PortSymbol* port = nullptr;
    hir::StructuralSubroutineId id;
  };
  // The subroutine evaluating a name a view gives a computed value (LRM
  // 25.5.4).
  struct ViewRead {
    const slang::ast::ModportSymbol* modport = nullptr;
    const slang::ast::ModportPortSymbol* port = nullptr;
    hir::StructuralSubroutineId id;
  };
  // The subroutine evaluating a formal's default (LRM 13.5.3), for a call that
  // omits the formal.
  struct ArgumentDefault {
    const slang::ast::SubroutineSymbol* subroutine = nullptr;
    const slang::ast::FormalArgumentSymbol* formal = nullptr;
    hir::StructuralSubroutineId id;
  };
  // The subroutine evaluating the operand or the `iff` qualifier of one event
  // of a clocking block's clocking event (LRM 14.3, 9.4.2.3), for a unit
  // clocking a sequence or property the block declares (LRM 14.13, 16.16):
  // the operand's value, and whether the qualifier holds.
  struct ClockingExpression {
    const slang::ast::ClockingBlockSymbol* block = nullptr;
    const slang::ast::Expression* expression = nullptr;
    EvaluatorAnswer answer = EvaluatorAnswer::kValue;
    std::string name;
    hir::StructuralSubroutineId id;
  };
  // What lands a drive of a clocking output (LRM 14.16): it waits for the
  // drive to mature and then for the Re-NBA region the output's skew names
  // (LRM 14.4), which only the scope declaring the block knows, so a drive from
  // any unit calls it. Nothing the source wrote is its body; it is built a
  // layer down, from the block.
  struct ClockingLanding {
    std::string name;
    hir::ClockingOutputLanding lands;
  };
  using Callable = std::variant<
      Subroutine, PortDefault, ViewRead, ArgumentDefault, ClockingExpression,
      ClockingLanding>;
  // Finds a callable by the declaration holding the expression it evaluates,
  // or the subroutine it is. A clocking block's evaluators are found through
  // the block's events, and what lands a clocking output's drives by the name
  // its block and clockvar give it, so neither is found by a declaration.
  struct ByHolder {
    using Key = const slang::ast::Symbol*;
    using Hash = std::hash<Key>;
    auto operator()(const Callable& callable) const -> Key;
  };

  // A loop generate, with whatever blocks it counted out (LRM 27.4).
  struct Loop {
    hir::GenerateId id;
    const slang::ast::GenerateBlockArraySymbol* loop = nullptr;
  };
  // A conditional generate (LRM 27.5): where the source wrote it among the
  // generate constructs of its scope.
  struct Choice {
    hir::GenerateId id;
    std::uint32_t construct = 0;
  };
  using Construct = std::variant<Loop, Choice>;

  // A named block or task a `disable` ends (LRM 9.6.2), and which declaration
  // of the unit it is.
  struct DisableTarget {
    const slang::ast::Symbol* symbol = nullptr;
    support::DefPath path;
  };

  // A subroutine the scope leaves to a connected module to define (LRM 25.7),
  // and whether every connected module may define it (LRM 25.7.4).
  struct Extern {
    const slang::ast::SubroutineSymbol* symbol = nullptr;
    hir::ExternForm form = hir::ExternForm::kExtern;
  };

  // A name a view defines with an expression of its own (LRM 25.5.4): one
  // designating storage, or one whose value the scope's callable for it
  // computes.
  struct ViewPlace {
    const slang::ast::ModportPortSymbol* port = nullptr;
  };
  struct ViewComputed {
    const slang::ast::ModportPortSymbol* port = nullptr;
  };
  using ViewName = std::variant<ViewPlace, ViewComputed>;
  struct View {
    const slang::ast::ModportSymbol* modport = nullptr;
    std::vector<ViewName> names;
  };

  // A named clocking block of the scope (LRM 14.3): each event of its clocking
  // event, in the order its event list wrote them, with the callables
  // evaluating its operand and its qualifier.
  struct ClockingEntry {
    const slang::ast::SignalEventControl* event = nullptr;
    hir::PublishedCallableId operand;
    std::optional<hir::PublishedCallableId> condition;
  };
  struct Clocking {
    const slang::ast::ClockingBlockSymbol* block = nullptr;
    std::vector<ClockingEntry> events;
  };
  struct ByBlock {
    using Key = const slang::ast::ClockingBlockSymbol*;
    using Hash = std::hash<Key>;
    auto operator()(const Clocking& clocking) const -> Key {
      return clocking.block;
    }
  };

  // Which class of the unit an object of the scope is: each generate block
  // down to this scope as the application of its definition it is, and no step
  // for the unit's own scope.
  support::DefPath class_path;
  base::IndexedArena<Member, hir::PublishedMemberId, BySymbol> members;
  base::IndexedArena<Callable, hir::PublishedCallableId, ByHolder> callables;
  std::vector<Construct> generates;
  std::vector<DisableTarget> disable_targets;
  std::vector<Extern> externs;
  std::vector<View> views;
  base::IndexedArena<Clocking, hir::PublishedClockingBlockId, ByBlock>
      clockings;
};

// Where a walk stands once its steps are taken: still in this unit's layout,
// where what it reaches is this unit's own declaration, or on a scope reached
// through what it published -- one of another unit, or a generate block of
// this one -- where what it reaches is counted out of that publication.
struct InOwnScope {};

// A scope a walk stands on through what it published: this unit's record of
// what that scope published, and the named blocks and subroutines of it the
// name went on through, outermost first (LRM 23.9). Those are no objects, so
// they take no step; a declaration the name reaches there is one the scope
// published as held by the scope those lead to.
struct InPublishedScope {
  hir::ScopeClassId scope_class;
  std::vector<support::DefPathData> within;
};

using RoutePlace = std::variant<InOwnScope, InPublishedScope>;

// How a reader reaches a scope elsewhere on the elaborated hierarchy: where
// navigation starts, the descent from there, and where that leaves it. What
// the route ends at is not part of it, so one walk serves both a reference to
// storage some scope holds and a connection naming the scope itself.
struct ScopeRoute {
  hir::RouteBase base;
  std::vector<hir::PathStep> steps;
  RoutePlace place;

  // The route out `hops` enclosing edges of the reader's own layout, which
  // descends nowhere -- zero of them for the reader's own scope.
  static auto Enclosing(hir::StructuralHops hops) -> ScopeRoute {
    return ScopeRoute{
        .base = hir::InUnitBase{.hops = hops},
        .steps = {},
        .place = InOwnScope{}};
  }
};

// A hop of a descent this unit declares nothing about, as the front end says
// the name reached it: an instance, by the name of what stands for it in the
// scope above -- the instance or instance array declared there, or an
// interface port bound to it (LRM 25.3) -- and its position in each dimension
// of that; a scope the instance above was handed, the same way, `onto` then
// being an instance's body or a generate block; a block of a loop generate, by
// the label of the loop and the select the name wrote, evaluated in each object
// the name is read in (LRM 27.4); a block that stands alone or that a
// conditional chose, by where the source wrote its construct among those of its
// scope (LRM 27.5); or a named block, a subroutine or a clocking block, none of
// which is an object (LRM 23.9, 14.7). An instance and a block carry the
// declaration the front end resolved the name to, which is built where the name
// is read and says which class the object is. It is resolved against what the
// scope standing above it published, which is known only once the whole descent
// is in hand.
struct InstanceHop {
  const slang::ast::Scope* onto = nullptr;
  std::string name;
  std::vector<std::uint32_t> indices;
};
struct LoopBlockHop {
  const slang::ast::GenerateBlockSymbol* block = nullptr;
  hir::ExprId position;
};
struct ChosenBlockHop {
  const slang::ast::GenerateBlockSymbol* block = nullptr;
};
struct ProceduralHop {
  support::DefPathData step;
};
using NamedHop =
    std::variant<InstanceHop, LoopBlockHop, ChosenBlockHop, ProceduralHop>;

// A hop of a descent this unit declares: the step it stands as, and where that
// leaves the walk -- on the scope of another unit where this unit's
// declaration says which, a child it declares or the interface a port of it
// carries, and in its own layout otherwise.
struct DeclaredHop {
  hir::PathStep step;
  RoutePlace place;
};

// One hop of a descent: one this unit declares, or one resolved against what
// the scope above it published.
using DescentHop = std::variant<DeclaredHop, NamedHop>;

// Where a descent ends up: its steps, and where they leave a route taking them.
struct Descent {
  std::vector<hir::PathStep> steps;
  RoutePlace place;
};

// The same for a descent through published scope classes alone, which steps
// only through what each published and so stands on one of them.
struct PublishedDescent {
  std::vector<hir::PublishedStep> steps;
  InPublishedScope place;
};

// The instance an interface port is bound to at one of its positions (LRM
// 25.3), and that position in each dimension the port declares.
struct BoundInstance {
  const slang::ast::InstanceSymbol* instance = nullptr;
  std::vector<std::uint32_t> selects;
};

// Where a name that stays inside the reader's instance starts.
struct FromReader {};

// Where a name searched upward starts (LRM 23.8): the base the route takes,
// and `below`, the enclosing scope the search landed in, which the descent
// starts under.
struct RouteStart {
  const slang::ast::Scope* below = nullptr;
  hir::EnclosingScopeBase base;
};

// The select a route takes for a loop's block it passes, lowered beside the
// route.
using LoopSelectOf =
    std::function<hir::ExprId(const slang::ast::GenerateBlockSymbol&)>;

// A scope while it is built: the lowerer building it and what it builds.
struct ScopeUnderConstruction {
  StructuralScopeLowerer* lowerer = nullptr;
  hir::StructuralScope* scope = nullptr;
};

// The distinct clocking events a scope and the code replicated with it name,
// each at the position of its id, and those of one hash by it.
struct NamedClockingEvents {
  base::Arena<ClockingEvent, hir::ClockingEventId> events;
  std::unordered_multimap<std::size_t, hir::ClockingEventId> by_hash;
};

// The distinct selects of a loop's block the routes a scope holds take, each
// lowered once beside them, so two names written alike take one route: those a
// name wrote, by the hash of what each is written with, and the index of a
// block no name wrote a select for, by its value.
struct LoopBlockSelects {
  struct Written {
    const slang::ast::Expression* select = nullptr;
    std::vector<ExpansionInstance> within;
    hir::ExprId lowered;
  };
  std::unordered_multimap<std::size_t, Written> written;
  std::unordered_map<std::int64_t, hir::ExprId> indices;
};

// A step of the path a name takes, and how many of the sequence and property
// instances around the reader, outermost first, are around where the step was
// written: its select is read there (LRM 16.8).
struct WrittenStep {
  slang::ast::HierarchicalReference::Element element;
  std::size_t expansions_around = 0;
};

// The steps of `path`, written within `expansions_around` instances.
auto StepsOf(
    std::span<const slang::ast::HierarchicalReference::Element> path,
    std::size_t expansions_around) -> std::vector<WrittenStep>;

// Where a route to a scope starts -- at the reader, for a name that stays
// inside the reader's instance and where no name is involved at all, or where
// a name that left it starts -- and the path the source wrote for it. Each
// select that path writes for a loop generate picks the block the route
// passes, in each object the route is walked from (LRM 23.6, 27.4); a route
// no name writes, to the scope a class belongs to, passes no loop it would
// have to pick a block of. Each interface port that path passes stands for the
// instance bound to it in the object the route has reached there (LRM 25.3).
// The path of a name the body of a sequence or property writes goes on from
// the one its declaration was reached by.
struct RouteOrigin {
  std::variant<FromReader, RouteStart> start;
  std::vector<WrittenStep> written;
};

// Whether the declaration the front end resolved a name to is what the name
// reaches in every object of the scope being lowered: only for a name that
// stays inside the reader's instance and passes no generate block and no
// interface port. One that left the instance reaches what stands where it
// lands in each instance (LRM 23.8), which body a generate block is, is each
// object's own (LRM 27.4, 27.5), and so is what a port is bound to (LRM 25.3),
// so for each of them the resolved declaration is the target only in the
// elaboration the front end resolved it in.
[[nodiscard]] auto NamesOwnDeclaration(const RouteOrigin& origin) -> bool;

// The name of the member holding the scope at `position` of those an instance
// is handed. It holds a space, which no identifier does (LRM 5.6.1), so no name
// of the source reaches the member.
[[nodiscard]] auto HandedScopeName(std::size_t position) -> std::string;

// The refusal of a name written at `span` that no route this compiler builds
// leads to, `name` being what the name ends at.
[[nodiscard]] auto NotReachedFromHere(
    source::SpanId span, std::string_view name)
    -> std::unexpected<diag::Diagnostic>;

// The refusal of a type used at `span` that is a type of `scope`, where no
// route this compiler builds leads to an object of that scope.
[[nodiscard]] auto InstanceOfTypeNotReached(
    source::SpanId span, const slang::ast::Scope& scope)
    -> std::unexpected<diag::Diagnostic>;

// A static variable, or a constant each object built from the scope is handed
// or works out, that one of the scope's bodies writes in the block or
// subroutine `lexical_scope` (LRM 6.21): a data object of the scope, minted
// with the scope's own and defined by the scope rather than by any body.
struct WrittenStatic {
  const slang::ast::ValueSymbol* symbol = nullptr;
  hir::StructuralDataObjectId id;
  const slang::ast::Symbol* lexical_scope = nullptr;
};

// A parameter or a type parameter written in the block or subroutine
// `lexical_scope` of the scope whose value every object built from the scope
// holds alike, so that nothing of an object holds it and the scope describes
// it as written there (LRM 37.28).
struct WrittenConstant {
  const slang::ast::Symbol* symbol = nullptr;
  const slang::ast::Symbol* lexical_scope = nullptr;
};

// The declarations of one structural scope that a peer may name before the
// scope is built, minted here and handed to the scope when it is.
struct ScopeDeclarations {
  std::vector<WrittenStatic> written_statics;
  std::vector<WrittenConstant> written_constants;
  base::Registry<hir::StructuralDataObjectDecl, hir::StructuralDataObjectId>
      structural_data_objects;
  base::Registry<hir::SubroutineDecl, hir::StructuralSubroutineId>
      structural_subroutines;
  base::Registry<hir::Process, hir::ProcessId> processes;
  base::Registry<hir::Generate, hir::GenerateId> generates;
  base::Registry<hir::InstanceMemberDecl, hir::InstanceMemberId>
      instance_members;
  base::Registry<hir::InterfacePortDecl, hir::InterfacePortId> interface_ports;
  base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>
      procedural_scopes;
  base::Registry<hir::ClockingBlockDecl, hir::ClockingBlockId> clocking_blocks;
};

// What declaring one structural scope made, for the walks inside it: the frame
// a walk there stands in, the declarations handed to the scope once it is
// built, what it publishes, and the identity of each declaration it makes,
// found by the front end's symbol for it -- or, for an expression another unit
// asks this one to evaluate, by the expression. A name from outside the scope
// reaches what it declares through what it published (LRM 23.6), so the record
// lives only while the scope is declared or lowered, as a resolver's scope of
// bindings does while its walk is inside.
struct DeclaredScope {
  const slang::ast::Scope* scope = nullptr;
  ScopeFrameId frame;
  ScopeDeclarations declarations;
  ScopePublicationRecord publication;
  // A variable or a net, both named signals a reference binds to the same way.
  std::unordered_map<
      const slang::ast::ValueSymbol*, hir::StructuralDataObjectId>
      data_object_bindings;
  std::unordered_map<const slang::ast::Symbol*, hir::InterfacePortId>
      interface_port_bindings;
  // The member holding each scope the instance is handed, by its position among
  // them. Only an instance's own scope has any.
  std::vector<hir::InterfacePortId> handed_scopes;
  std::unordered_map<
      const slang::ast::SubroutineSymbol*, hir::StructuralSubroutineId>
      subroutine_bindings;
  std::unordered_map<const slang::ast::Expression*, hir::StructuralSubroutineId>
      evaluator_bindings;
  // The DPI-C imports declared here, each of which a `context` import observes
  // for the duration of its foreign call (LRM 35.5.3).
  std::unordered_set<const slang::ast::SubroutineSymbol*> foreign_imports;
  // An instance, or a conditional generate's alternative; a loop's block is
  // a block of the loop's one construct.
  std::unordered_map<const slang::ast::Symbol*, DeclaredOwnedChild>
      owned_child_bindings;
  std::unordered_map<
      const slang::ast::GenerateBlockArraySymbol*, hir::GenerateId>
      loop_generate_bindings;
  std::unordered_map<const slang::ast::ClockingBlockSymbol*, DeclaredClocking>
      clocking_bindings;
  // The variable inside the clocking blocks every output onto one variable
  // writes, by that variable (LRM 14.16.2).
  std::unordered_map<
      const slang::ast::VariableSymbol*, hir::StructuralDataObjectId>
      clocking_driving_variable_bindings;
  std::unordered_map<const slang::ast::ProceduralBlockSymbol*, hir::ProcessId>
      process_bindings;
  std::unordered_map<const slang::ast::Symbol*, hir::ProceduralScopeId>
      procedural_scope_bindings;
};

// What every unit's lowering reads and none of them changes: whether
// assertions are turned off for the run and what a force takes over, what
// decides the name of every unit, which every party naming one reads, what any
// statement of the design may take over, the class defining each class of `std`
// a design names, the coverage library's classes where the design asks for
// coverage, and which specializations of instances each text names, which only
// the design as a whole can make. The slang compilation itself is deliberately
// absent: walking top instances is the driver's job, and a unit lowering that
// could reach it would be able to read another unit.
class LoweringFacts {
 public:
  LoweringFacts(
      support::LoweringPolicy policy, const InstanceNames& names,
      const GenerateConstructs& generates,
      const TakeoverTargets& takeover_targets,
      const StdDefinitions& std_classes,
      const std::optional<CoverageLibrary>& coverage,
      const NamedSpecializations& named_specializations)
      : policy_(std::move(policy)),
        names_(&names),
        generates_(&generates),
        takeover_targets_(&takeover_targets),
        std_classes_(&std_classes),
        coverage_(&coverage),
        named_specializations_(&named_specializations) {
  }

  // The class Lyra defines for `cls`, a class `std` declares, or nothing where
  // Lyra defines none.
  [[nodiscard]] auto StdDefinitionOf(const slang::ast::ClassType& cls) const
      -> const slang::ast::ClassType* {
    const auto it = std_classes_->find(&cls);
    return it == std_classes_->end() ? nullptr : it->second;
  }

  // What every covergroup's class is written over (LRM 19). The compilation
  // reads it wherever a covergroup or a coverage function is written, and only
  // those ask for it.
  [[nodiscard]] auto Coverage() const -> const CoverageLibrary& {
    if (!coverage_->has_value()) {
      throw InternalError(
          "a design asking for coverage was compiled without the coverage "
          "library -- please report this as a bug");
    }
    return **coverage_;
  }

  [[nodiscard]] auto AssertionPolicy() const -> support::AssertionPolicy {
    return policy_.assertions;
  }

  [[nodiscard]] auto CovergroupPolicy() const -> support::CovergroupPolicy {
    return policy_.covergroups;
  }

  [[nodiscard]] auto ForceTargets() const -> support::ForceTargets {
    return policy_.force_targets;
  }

  [[nodiscard]] auto Names() const -> const InstanceNames& {
    return *names_;
  }

  // What every scope's generate constructs are, kept once for the design.
  [[nodiscard]] auto Generates() const -> const GenerateConstructs& {
    return *generates_;
  }

  // Whether some statement of the design, in whatever unit, may force the
  // variable or net `declared` or assign it by a procedural `assign` (LRM
  // 10.6), in any object built from its declaration.
  [[nodiscard]] auto MayBeTakenOver(
      const slang::ast::ValueSymbol& declared) const -> bool {
    return takeover_targets_->Contains(declared);
  }

  // The specializations of instances the text of `holder`, a class or a scope
  // of the design hierarchy, names.
  [[nodiscard]] auto SpecializationsNamedIn(const slang::ast::Scope& holder)
      const -> std::span<const slang::ast::ClassType* const> {
    return named_specializations_->In(holder);
  }

 private:
  support::LoweringPolicy policy_;
  const InstanceNames* names_;
  const GenerateConstructs* generates_;
  const TakeoverTargets* takeover_targets_;
  const StdDefinitions* std_classes_;
  const std::optional<CoverageLibrary>* coverage_;
  const NamedSpecializations* named_specializations_;
};

// Per-unit lowerer, over a design element's body, a package, a `$unit` scope or
// a class specialization lowered on its own. It holds the in-progress
// compilation unit together with the registries that record which
// HIR identity this unit gave each slang symbol, so a reference resolves
// against what the unit already decided rather than by re-reading the frontend.
//
// A unit lowers in two phases, and every unit completes the first before any
// unit begins the second. `Declare` reads this unit's own declarations and
// nothing else, which is what lets the design run it for every unit in any
// order; `LowerBodies` lowers what executes, against the signatures the first
// phase produced. The compilation unit is populated across both and moved out
// by the second's return; afterwards the lowerer holds no IR.
class UnitLowerer {
 public:
  // The unit holding the declarations whose own source `home` is: a design
  // element's body, a package, a `$unit` scope, or a free-standing
  // specialization, which is lowered from the scope declaring its generic and
  // holds nothing of that scope but itself.
  //
  // A design element's body is one text every application of it shares, and
  // `home` is the body of one of them, and `environment` is everything that
  // text reaches outside itself. What is compiled is a function of the two, so
  // lowering any other application with an equal environment gives the same
  // unit. A namespace's body reaches outside itself through no instance,
  // and its environment holds nothing.
  UnitLowerer(
      LoweringFacts facts, const slang::ast::Symbol& home,
      Environment environment, hir::LoweringRef names);

  // The body phase reads through a reader recording into this object's own
  // record, so the object stays where it was made.
  UnitLowerer(const UnitLowerer&) = delete;
  auto operator=(const UnitLowerer&) -> UnitLowerer& = delete;
  UnitLowerer(UnitLowerer&&) = delete;
  auto operator=(UnitLowerer&&) -> UnitLowerer& = delete;
  ~UnitLowerer() = default;

  // The declaration phase: everything this unit states about itself, including
  // the signature it publishes. Reads no other unit, so a body that later
  // references one cannot observe whether it had been declared yet. What it
  // refuses, and the compiler's own failure while it declares, is reported into
  // `sink`, and it answers whether it declared.
  auto Declare(diag::DiagnosticSink& sink) -> bool;

  // The same declaration, made to compare what one specialization publishes
  // with what another does before any unit is named, which declares no unit.
  // Each generate block's class goes to `block_classes` as it is published,
  // and the signature keeps none of them.
  auto DescribeForGrouping(
      diag::DiagnosticSink& sink, const BlockClassConsumer& block_classes)
      -> bool;

  // What this unit publishes, moved out once its declaration phase has run.
  // The design collects these before any body lowers and hands each unit the
  // ones it may read.
  [[nodiscard]] auto TakeSignature() -> hir::UnitSignature;

  // The value of each parameter a namespace declares, under its name, moved
  // out with the signature; nothing for a design element, whose parameters
  // another unit reads off its own elaboration of the instance.
  [[nodiscard]] auto LoweringName() const -> const std::string& {
    return lowering_;
  }
  [[nodiscard]] auto TakeValues() -> std::optional<hir::NamespaceValues>;

  // The body phase: everything this unit executes, resolved against what the
  // design's units published. Which of those publications this unit ends up
  // depending on is the set it reads, so nothing decides that set in advance.
  // The unit's own scope is lowered from the instance it is named for, and
  // comes back as the implementation it is, named as `implementations` names
  // it, beside how its objects are built. A parameter `held_alike` holds is
  // read as this lowering's value of it, which every object or class
  // specialization of the unit holds; it is still declared and handed, so what
  // the unit publishes depends on no other of them. A member holding what is
  // not yet supported is reported into `sink` and the walk goes on to the next,
  // so every such member is named; then nothing comes back. What it finds to
  // warn of goes into `sink` too, as it is found, and so does the compiler's
  // own failure while it lowers, after which nothing comes back either.
  auto LowerBodies(
      const hir::UnitSignatures& signatures, Bodies& implementations,
      const ParametersHeldAlike& held_alike, diag::DiagnosticSink& sink)
      -> std::optional<hir::Lowering>;

  // The declaration `declaration` as an owner of the pieces of source lowered
  // inside it, known by where the front end says it is declared.
  auto EnterOwner(const slang::ast::Symbol& declaration)
      -> source::EnteredOwner {
    return numbering_.Enter(frontend::PointSpanOf(declaration.location));
  }

  // The frame `member`, a member of a scope of this unit, is lowered and
  // described in. An instance a bind directive inserts (LRM 23.11), with the
  // connections it writes, and a net those connections declare implicitly
  // (LRM 6.10) are in a frame whose pieces of source are supplied to the
  // definition from outside it, since each object may have had them written
  // somewhere else; every other member is in `frame` itself.
  [[nodiscard]] auto MemberFrame(
      const slang::ast::Symbol& member, const WalkFrame& frame) -> WalkFrame;

  // A frame for code a walk enters from no frame of its own -- the unit's own
  // scope, a class's bodies, a covergroup's -- numbering what it meets in this
  // lowering, within the unit's own declaration until something it enters
  // declares an owner of its own.
  [[nodiscard]] auto OutermostFrame() -> WalkFrame {
    WalkFrame frame;
    frame.numbering = &numbering_;
    frame.source_owner = EnterOwner(scope_->asSymbol()).owner;
    return frame;
  }

  // The piece of source at `span`, met by work that walks no code of its own
  // -- a type, a published signature -- and so is numbered within the unit's
  // own declaration.
  [[nodiscard]] auto InternSpan(source::Span span) -> source::SpanId {
    return OutermostFrame().InternSpan(span);
  }

  // Reports what the phase running refuses or warns of, into the sink that
  // phase was handed.
  void Report(diag::Diagnostic reported) {
    sink_->Report(std::move(reported));
  }

  // Whether the phase running has reported an error, after which what reads
  // the whole of that phase's work does not run.
  [[nodiscard]] auto Reported() const -> bool {
    return sink_->HasErrors();
  }

  // Read access to the in-progress unit. Handlers reach the unit's type vocab
  // and builtins through this accessor; downstream consumers post-Run use the
  // same `hir::CompilationUnit` interface.
  [[nodiscard]] auto Unit() const -> const hir::CompilationUnit& {
    return unit_;
  }

  // Gives every member this namespace declares its position, and says which
  // declaration of its scope each is.
  void DeclareOwnNamespace();

  // Defines the variable this namespace keeps under `name` (LRM 26.2, 6.21).
  void DefineNamespaceVariable(
      const support::QualifiedName& name, hir::StructuralDataObjectId object);

  // The slang scope this unit's root stands for -- a design element's body, a
  // package or a `$unit` scope, which for a free-standing specialization is
  // the one declaring its generic. A constant expression the
  // lowering must evaluate itself (an LRM 20.7 dimension index) is evaluated
  // against its symbol.
  [[nodiscard]] auto SourceScope() const -> const slang::ast::Scope& {
    return *scope_;
  }

  // Whether this unit holds `decl`. A scope of the unit may declare what
  // another unit holds -- a generic's specializations -- so every walk of one
  // asks it.
  [[nodiscard]] auto Owns(const slang::ast::Symbol& decl) const -> bool;

  // The members of `scope` this unit holds. A unit whose home is not its root
  // scope holds none of that scope's own members, so it reads none of them, or
  // each specialization would cost what that whole scope declares.
  [[nodiscard]] auto OwnMembersOf(const slang::ast::Scope& scope) const {
    const bool holds_any = &scope != scope_ || home_ == scope_;
    return MembersOf(scope) |
           std::views::take_while(
               [holds_any](const slang::ast::Symbol&) { return holds_any; }) |
           std::views::filter([this](const slang::ast::Symbol& member) {
             return Owns(member);
           });
  }

  // Lowers a slang type to a HIR TypeId. Identity is the pool's and is
  // structural, so what the frontend-keyed memo here adds is only a shortcut
  // past the translation work for a type already translated; two frontend
  // spellings of one type reach the same id whether or not either took it.
  auto InternType(const slang::ast::Type& type, source::Span span)
      -> diag::Result<hir::TypeId>;

  // The declaration of a type -- a typedef, or an enumeration, a structure or a
  // union -- as this unit names it.
  [[nodiscard]] auto TypeDeclarationOf(const slang::ast::Symbol& declared) const
      -> hir::TypeDeclarationRef;

  // Has the code state which specialization of its unit it is of, which it does
  // where it names something of the program kept for that one alone.
  void StateSpecialization() {
    states_specialization_ = true;
  }

  // Records what a declared type of this unit's own declares, as `define`
  // works it out from the unit's declaration, the first time the type is
  // named. Another unit's is what that unit published, taken when it is read,
  // so nothing of another unit's declaration is read.
  template <typename Define>
  auto DefineType(const hir::TypeDeclarationRef& declaration, Define define)
      -> diag::Result<void> {
    if (!unit_.Declares(declaration) ||
        unit_.type_definitions.Find(declaration) != nullptr) {
      return {};
    }
    diag::Result<hir::TypeDefinition> definition = define();
    if (!definition) return std::unexpected(std::move(definition.error()));
    unit_.type_definitions.Define(declaration, *std::move(definition));
    return {};
  }

  // What a declared type this unit names declares: its own, as it defined it,
  // and one it did not define -- another unit's, or one a block only another
  // specialization of this unit built declares -- as its unit published it,
  // taken the first time it is asked for, which is after every unit has
  // published.
  auto TypeDefinitionOf(const hir::TypeDeclarationRef& declaration)
      -> const hir::TypeDefinition&;
  auto DefinitionOf(const hir::EnumType& type) -> const hir::EnumDefinition& {
    return std::get<hir::EnumDefinition>(TypeDefinitionOf(type.declaration));
  }
  auto DefinitionOf(const hir::UnpackedStructType& type)
      -> const hir::UnpackedStructDefinition& {
    return std::get<hir::UnpackedStructDefinition>(
        TypeDefinitionOf(type.declaration));
  }
  auto DefinitionOf(const hir::UnpackedUnionType& type)
      -> const hir::UnpackedUnionDefinition& {
    return std::get<hir::UnpackedUnionDefinition>(
        TypeDefinitionOf(type.declaration));
  }

  // The value the value parameter or specparam `param` holds where a name
  // reaching it is folded. One this unit or another instance declares is the
  // constant the front end settled it to, and one a namespace or a class
  // specialization declares is the value that unit published. One it cannot
  // hold is refused at `span`.
  [[nodiscard]] auto ParameterValueOf(
      const slang::ast::ValueSymbol& param, source::SpanId span) const
      -> diag::Result<hir::ConstantValue>;

  // The type of `expr`, which is the one way an expression's type is interned.
  // What a declaration types -- a name, a member, an element, a user
  // subroutine's result, a pattern or a `new` typed by what it is assigned to
  // -- and what its own text types, a literal, keep that type, since a select
  // or a key is read against its range. What an operation yields -- an
  // operator, a conversion, an assignment, a part-select, a concatenation and
  // its kin, a system subroutine's result -- and an unbased unsized literal,
  // which is as wide as its context (LRM 5.7.1), have no range of their own
  // and are typed as what an operation yields, below.
  auto InternExpressionType(
      const slang::ast::Expression& expr, source::Span span)
      -> diag::Result<hir::TypeId>;

  // The type of a value with no range of its own -- what an operation yields
  // -- numbered from zero in the direction its outermost dimension runs. No
  // clause fixes that range (LRM 11.6.1 and 11.8.1 fix a width and a
  // signedness, 11.4.11 and 7.4.5 an element count), and the front end hands
  // up one it took from an operand or settled from a select's base, which
  // differs between two instances whose identity is one. The bounds of that
  // range are read as elaboration constants of the object, and an index the
  // program writes is moved into this numbering by its lowest one.
  auto InternResultType(const slang::ast::Type& type, source::Span span)
      -> diag::Result<hir::TypeId>;

  // Adds a type the lowering itself composes rather than reads off the
  // frontend -- the array of a type's per-dimension query results that an LRM
  // 20.7 query selects from when its dimension is named at run time. There is
  // no frontend type to take the shortcut on, so it goes straight to the pool.
  auto AddComposedType(hir::Type type) const -> hir::TypeId;

  // The type a class property is held as: the type it was declared with, or a
  // weak handle of it where Lyra's definitions hold it weakly (LRM 8.30).
  auto InternPropertyType(
      const slang::ast::ClassPropertySymbol& prop, source::Span span)
      -> diag::Result<hir::TypeId>;

  // A type importer taking this unit's types into its own signature, naming
  // every class the way the signature does.
  auto PublishingImporter(hir::TypeImportMemo& memo) -> hir::TypeImporter;

  // A type importer taking `signature`'s types into this unit's pool, naming
  // every class the way this unit does.
  auto ReadingImporter(const hir::UnitSignature& signature)
      -> hir::TypeImporter;

  // Takes a type another unit published into this unit's own pool, and answers
  // with the identity this unit knows it by. The published pool's identities
  // index storage that unit carries, so what crosses is the type's structure,
  // re-identified here; a type taken twice out of one signature is taken once.
  auto ImportSignatureType(
      const hir::UnitSignature& signature, hir::TypeId published)
      -> hir::TypeId;

  // What the units this one references published, for a lowering that reaches
  // across the unit boundary, each read recorded as this lowering's. Reachable
  // only once bodies lower: the declaration phase reads this unit alone, so it
  // has none.
  [[nodiscard]] auto Signatures() const -> const hir::SignatureReader& {
    if (!signatures_.has_value()) {
      throw InternalError(
          "UnitLowerer::Signatures: another unit's signature is reachable only "
          "while bodies lower; the declaration phase reads this unit alone");
    }
    return *signatures_;
  }

  // This unit's record of the class `instance` is an object of: the class of
  // the unit its specialization compiled to.
  auto ScopeClassOfInstance(const slang::ast::InstanceSymbol& instance)
      -> hir::ScopeClassId;

  // The same class named without being read, as a type naming an interface
  // (LRM 25.9) names it: the name alone reads nothing of that unit, and a
  // name reaching into the instance a handle holds reads the class there.
  auto InterfaceClassOf(const slang::ast::InstanceSymbol& instance)
      -> hir::ScopeClassId;

  // This unit's record of the class an instance of `unit_name` is an object
  // of, taken from that unit's signature the first time one is reached and
  // answered with the same identity every later time. Reaching another unit's
  // object is what declares the dependency on it, so its signature is in hand
  // here.
  auto ScopeClassOf(const std::string& unit_name) -> hir::ScopeClassId;

  // The same record of the scope class `class_path` that unit published: the
  // class of an instance of it, or of a generate block inside one.
  auto ScopeClassOf(
      const std::string& unit_name, const support::DefPath& class_path)
      -> hir::ScopeClassId;

  // The type of an object of the scope class `scope_class` records.
  [[nodiscard]] auto ScopeClassTypeOf(hir::ScopeClassId scope_class) const
      -> hir::TypeId;

  // Where a route ends that reaches the member the scope class `scope_class`
  // records published at `member`: what storage that member is and its type,
  // as that class stated them.
  [[nodiscard]] auto PublishedMemberLeafOf(
      hir::ScopeClassId scope_class, hir::PublishedMemberId member) const
      -> hir::PublishedMemberLeaf;

  // What the class `cls` declares: for a class of this unit, what interning it
  // computed; for one of another unit, what that unit published, taken from
  // its signature the first time this unit asks. Every class a unit declares
  // is published, so the answer always exists.
  auto DeclarationOf(hir::ClassId cls) -> const hir::ClassDeclaration&;

  // Which storage the declaration `value`, a member of a scope of this unit,
  // holds. One answer, so what this unit publishes about a declaration and
  // what a route to it reaches cannot differ.
  [[nodiscard]] auto DeclarationStorage(const slang::ast::ValueSymbol& value)
      -> diag::Result<hir::PublishedStorage>;

  // What the net `net` is declared as, its position numbered where the text
  // declaring it lies. A net whose kind no declaration here can hold is
  // refused there.
  [[nodiscard]] auto NetDeclarationOf(const slang::ast::NetSymbol& net)
      -> diag::Result<hir::StructuralNetDecl>;

  // Whether `declared` is a `ref` port's internal name, which stands for the
  // variable connected to it (LRM 23.3.3.2). The unit's ports decide it, so
  // this is answered once they are read, before any declaration is given
  // storage.
  [[nodiscard]] auto IsRefPortVariable(const slang::ast::Symbol& declared) const
      -> bool {
    return ref_port_variables_.contains(&declared);
  }

  // Whether `declared` is a variable one continuous assignment gives the whole
  // of its value (LRM 10.3.2), an input port's connection among them (LRM
  // 23.3.3). The unit's ports and its continuous assignments decide it, so this
  // is answered once both are read, before any declaration is given storage.
  [[nodiscard]] auto IsDrivenVariable(const slang::ast::Symbol& declared) const
      -> bool {
    return driven_variables_.contains(&declared);
  }

  // Mints a class of this unit into the unit's class registry: allocates the
  // `ClassId`, populates the shape, and returns the id. The caller carries the
  // proof that the class belongs to this unit -- the pre-pass walks only what
  // this unit holds, and a same-unit base link resolves through the reference
  // translator before flowing back here -- so no parent-chain query runs here.
  // A repeat call for the same class is idempotent: the cache entry the first
  // mint installed returns without re-work, which admits mutual reference
  // during body population.
  auto InternOwnClass(const slang::ast::ClassType& cls, source::Span span)
      -> diag::Result<hir::ClassId>;

  // The identity a slang class -- reached from an expression site or a
  // base-class link -- has in this unit, whichever unit declares it.
  // Classification runs at most once per class per unit: the first encounter
  // walks `cls.getParentScope()` to find the unit holding it and caches the
  // answer; every later encounter reads it. A class of this unit not yet
  // interned is minted lazily on this path, so a body reads the same identity
  // regardless of which route saw the class first.
  auto ResolveClass(const slang::ast::ClassType& cls, source::Span span)
      -> diag::Result<hir::ClassId>;

  // The same for a covergroup (LRM 19.3), which is identified as a class is.
  auto ResolveCovergroup(
      const slang::ast::CovergroupType& covergroup, source::Span span)
      -> diag::Result<hir::CovergroupId>;
  auto InternOwnCovergroup(
      const slang::ast::CovergroupType& covergroup, source::Span span)
      -> diag::Result<hir::CovergroupId>;

  // What the covergroup `covergroup` declares, whichever unit declares it: this
  // unit's own as it publishes it, or another unit's as that unit published
  // it, taken from its signature the first time this unit asks.
  auto CovergroupDeclarationOf(hir::CovergroupId covergroup)
      -> const hir::PublishedCovergroup&;

  // The method a class embedding `covergroup` publishes for making it (LRM
  // 19.4.1).
  auto PublishedFactoryOf(
      const slang::ast::CovergroupType& covergroup, source::Span span)
      -> diag::Result<hir::DeclaredMethod>;

  // The method of the class embedding `covergroup` that makes it (LRM 19.4.1),
  // none where no class embeds `covergroup`.
  auto FactoryTargetOf(
      const slang::ast::CovergroupType& covergroup, source::Span span)
      -> diag::Result<std::optional<hir::ClassMethodTarget>>;

  // Records what each other unit published about every covergroup of its that
  // this unit names, once the bodies have lowered, and names the coverage
  // library those covergroups are written over.
  auto ReadSignaturesOfNamedCovergroups() -> diag::Result<void>;

  // What this unit publishes about its own covergroup `covergroup`.
  auto PublishedCovergroupOf(
      const slang::ast::CovergroupType& covergroup, source::Span span)
      -> diag::Result<hir::PublishedCovergroup>;

  // Lowers every covergroup `scope` replicates, where a process of the scope
  // is lowered, so its expressions reach what a body of the scope reaches, and
  // hands the scope each with its code, those a class a namespace holds embeds
  // among them. One holding what is not yet supported is reported, and the
  // others are still lowered.
  auto PopulateCovergroupsReplicatedBy(const slang::ast::Scope& scope)
      -> hir::ReplicatedCovergroups;

  // Lowers every covergroup `cls`, a class a namespace holds, embeds (LRM
  // 19.4), as one more body of the class: at `class_frame`, so what its
  // expressions leave to the class's run-time class is what the class's own
  // bodies leave to it (LRM 8.25).
  void PopulateCovergroupsEmbeddedIn(
      const slang::ast::ClassType& cls, const WalkFrame& class_frame);

  // Lowers each of the covergroups waiting on `home`, at `frame`, into
  // `replicated`.
  void PopulateCovergroupsWaitingOn(
      const slang::ast::Scope& home, const WalkFrame& frame,
      hir::ReplicatedCovergroups& replicated);

  // The classes of the coverage library this unit names, recorded once
  // anything of this unit is a covergroup or reads one's coverage (LRM 19).
  auto NameCoverageLibrary(source::Span span) -> diag::Result<void>;

  // `counting`, the class counting the values of one of this unit's
  // coverpoints (LRM 19.5.7), whose methods the unit calls.
  void NameCoverpointClass(
      const slang::ast::ClassType& counting, hir::ClassId id);

  // Every member of the library the unit's covergroups are written over, each
  // resolved once, once the bodies have lowered and the declarations of the
  // library's classes can be read; nothing where the unit names no library.
  void ResolveCoverageLibrary();

  // The coverpoints and crosses `body` declares, counted as every unit counts
  // them.
  [[nodiscard]] auto ItemsOf(const slang::ast::CovergroupBodySymbol& body)
      -> const CoverageItems&;

  // A coverpoint or a cross, by the covergroup declaring it and its place
  // there (LRM 19.5, 19.6).
  auto CoverpointRefOf(
      const slang::ast::CoverpointSymbol& point, source::Span span)
      -> diag::Result<hir::CoverpointRef>;
  auto CrossRefOf(const slang::ast::CoverCrossSymbol& cross, source::Span span)
      -> diag::Result<hir::CrossRef>;

  // What a class `std` declares, or one of its methods, stands for: Lyra's
  // definition of it. Any other class or method stands for itself.
  [[nodiscard]] auto Defining(const slang::ast::ClassType& cls) const
      -> const slang::ast::ClassType*;
  [[nodiscard]] auto Defining(const slang::ast::SubroutineSymbol& method) const
      -> const slang::ast::SubroutineSymbol*;

  // `member`, a method or a constraint block the class `owner` declares, at the
  // position the class places it, which every unit counts alike from the
  // class's declaration.
  auto MakeClassMethodTarget(
      const slang::ast::ClassType& owner, const slang::ast::Symbol& member,
      source::Span span) -> diag::Result<hir::ClassMethodTarget>;
  // The behavior a call naming the instance method `method` dispatches on (LRM
  // 8.20), as the method that introduced it, which is `method` itself where it
  // overrides none.
  auto BehaviorNamedBy(
      const slang::ast::SubroutineSymbol& method, source::Span span)
      -> diag::Result<hir::ClassMethodTarget>;

  // The identity of the class the type `type` names.
  auto ResolveClassType(const slang::ast::Type& type, source::Span span)
      -> diag::Result<hir::ClassId>;

  // The interface a subroutine's own declaration states: its call protocol and
  // each formal's direction and type (LRM 13.5), in this unit's types. It is
  // what a unit publishes about a subroutine it declares, and what a call to
  // one of this unit's own namespace subroutines takes.
  auto MakeCalleeInterface(
      const slang::ast::SubroutineSymbol& sym, source::Span span)
      -> diag::Result<hir::CalleeInterface>;

  // The interface of a function evaluating an expression for a caller that
  // hands it `parameters`.
  auto MakeEvaluatorInterface(
      std::span<const EvaluatorParameter> parameters, source::Span span)
      -> diag::Result<hir::CalleeInterface>;

  // The type the function evaluating `formal`'s default answers.
  auto InternDefaultType(
      const slang::ast::FormalArgumentSymbol& formal, source::Span span)
      -> diag::Result<hir::TypeId>;

  // The type the function evaluating `clocking` answers: the operand's own,
  // which is what the event is taken of, or the `bit` saying whether a
  // qualifier holds, whatever the qualifier's type.
  auto InternClockingAnswerType(
      const ScopePublicationRecord::ClockingExpression& clocking)
      -> diag::Result<hir::TypeId>;

  // The namespace `unit` is (LRM 26.2, 3.12.1), entered the first time a name
  // reaches it with what it published, this unit included.
  auto NamespaceOf(const slang::ast::Symbol& unit) -> hir::NamespaceId;
  // The same for the namespace the unit named `unit_name` is.
  auto NamespaceNamed(std::string unit_name) -> hir::NamespaceId;

  // The reference to the variable the namespace `unit` keeps under `name`: one
  // it declares, or a static variable one of its subroutines declares, a
  // formal included (LRM 26.2, 6.21, 13.3.2).
  [[nodiscard]] auto NamespaceValueRefOf(
      const slang::ast::Symbol& unit, const support::QualifiedName& name)
      -> hir::NamespaceValueRef;

  // The reference to `sym`, a subroutine a namespace declares (LRM 26.3).
  [[nodiscard]] auto NamespaceSubroutineOf(
      const slang::ast::SubroutineSymbol& sym) -> hir::NamespaceSubroutineRef;

  // The property `prop` of the class `owner`, at the position the property of
  // that name has in the class's declaration, whichever unit declares it.
  [[nodiscard]] auto MakeClassPropertyTarget(
      const slang::ast::ClassType& owner,
      const slang::ast::ClassPropertySymbol& prop, source::Span span)
      -> diag::Result<hir::ClassPropertyTarget>;

  // `object`, a handle a member the class `cls` declares is reached through,
  // as a handle of `cls`: one of a class extending it is converted (LRM 8.14),
  // as clang converts an object to the base a member belongs to. So an access
  // relies on the class declaring the member and on nothing more of the
  // handle's own. `this` stands as it is, being no handle anything holds.
  [[nodiscard]] auto ObjectHavingMembersOf(
      hir::ClassId cls, hir::ExprId object, const WalkFrame& frame,
      source::Span span) const -> hir::ExprId;

  // Every member of `cls` holding a method position, in the order the class
  // places them, which every unit counts alike from the class's declaration.
  [[nodiscard]] auto MethodsOf(const slang::ast::ClassType& cls)
      -> const ClassMethods&;

  // At the position of each formal of `cls`'s constructor that has a default,
  // the method evaluating it (LRM 13.5.3): the class's own for a formal of its
  // own, and for one its `default` keyword took, the one evaluating the formal
  // of the constructor it extends that it was taken as, so a lineage of
  // `default`s reaches the class that wrote the default (LRM 8.17).
  [[nodiscard]] auto ConstructorDefaultsOf(
      const slang::ast::ClassType& cls, source::Span span)
      -> diag::Result<std::vector<std::optional<hir::ClassMethodTarget>>>;

  // The position `member` -- a method or a constraint block of `owner` -- has
  // in the class's declaration, whichever unit declares it.
  [[nodiscard]] auto MethodPositionIn(
      const slang::ast::ClassType& owner, const slang::ast::Symbol& member)
      -> hir::MethodId;

  // The position the member named `name` has in the declaration of `cls`,
  // whichever unit declares it.
  auto PropertyPositionOf(hir::ClassId cls, std::string_view name)
      -> hir::FieldId;
  auto StaticPropertyPositionOf(
      hir::ClassId cls, const support::QualifiedName& name)
      -> hir::StaticPropertyId;

  // The position `found` names, which a class the front end resolved a name in
  // always has.
  template <typename Id>
  auto Positioned(
      hir::ClassId cls, std::string_view name, std::optional<Id> found) const
      -> Id {
    if (found.has_value()) return *found;
    const hir::ClassKey& key = unit_.classes.KeyOf(cls);
    throw InternalError(
        std::format(
            "UnitLowerer: class '{}' of unit '{}' declares no member '{}' a "
            "name resolved to -- please report this as a bug",
            support::DisplayOf(key.class_path), key.unit_name, name));
  }

  [[nodiscard]] auto Sensitivity() const -> SensitivityAnalyzer& {
    return sensitivity_;
  }

  // The clocking event the procedure `containing` settles for a construct that
  // names none of its own -- its inferred clock (LRM 16.14.6), and otherwise
  // its scope's default clocking (LRM 14.12). Nothing where `containing` is no
  // procedure.
  [[nodiscard]] auto InferredProcedureClock(
      const slang::ast::Symbol& containing) const
      -> const slang::ast::TimingControl*;

  // Whether `member`, declared in a block or a subroutine of a body, is storage
  // of the object the body runs on rather than of one run of it -- clang's
  // static local: a variable with static lifetime (LRM 6.21), or a constant
  // each object built from this unit is handed or works out, which is read
  // there unless every object holds it alike.
  [[nodiscard]] auto IsStaticLocal(const slang::ast::Symbol& member) const
      -> bool;
  // Whether `member`, declared in a block or a subroutine of a body, is a
  // parameter or a type parameter every object built from this unit holds
  // alike, which the scope describes as written there (LRM 37.28).
  [[nodiscard]] auto IsWrittenConstant(const slang::ast::Symbol& member) const
      -> bool;
  // Whether `block` directly declares a member the scope states as written in
  // it: a static local or a constant written there.
  [[nodiscard]] auto DeclaresMembersOfTheScope(
      const slang::ast::Scope& block) const -> bool;

  [[nodiscard]] auto AssertionPolicy() const -> support::AssertionPolicy {
    return facts_.AssertionPolicy();
  }

  [[nodiscard]] auto CovergroupPolicy() const -> support::CovergroupPolicy {
    return facts_.CovergroupPolicy();
  }

  [[nodiscard]] auto Coverage() const -> const CoverageLibrary& {
    return facts_.Coverage();
  }

  [[nodiscard]] auto Names() const -> const InstanceNames& {
    return facts_.Names();
  }

  [[nodiscard]] auto Generates() const -> const GenerateConstructs& {
    return facts_.Generates();
  }
  // Whether some statement of the design may take `declared` over.
  [[nodiscard]] auto MayBeTakenOver(
      const slang::ast::ValueSymbol& declared) const -> bool {
    return facts_.MayBeTakenOver(declared);
  }

  // Where the value of a value parameter or a specparam comes from, for the
  // objects built from the scope declaring it, as this lowering reads it. One
  // another lowering declares is read as the constant it settled to. Only a
  // design element is built once per instance, so a package's parameters are
  // all fixed by its specialization.
  [[nodiscard]] auto ValueSourceOf(const slang::ast::ValueSymbol& param) const
      -> ParameterValueSource;
  // Whether each object built from the scope declaring a parameter holds a
  // value of it: supplied or computed at construction, rather than fixed by the
  // specialization.
  [[nodiscard]] auto HeldByEachObject(
      const slang::ast::ValueSymbol& param) const -> bool;

  // Binds `var` to the data object `local` of the scope declared at
  // `home_frame`, which a walk inside that scope is lowering.
  void MapStructuralDataObjectBinding(
      const slang::ast::ValueSymbol& var, ScopeFrameId home_frame,
      hir::StructuralDataObjectId local);
  // What the declaration pass reserved for a clocking block this unit
  // declares.
  [[nodiscard]] auto DeclaredClockingOf(
      const slang::ast::ClockingBlockSymbol& block) const
      -> const DeclaredClocking&;
  // The same, or nothing where another unit declares the block.
  [[nodiscard]] auto FindDeclaredClocking(
      const slang::ast::ClockingBlockSymbol& block) const
      -> const DeclaredClocking*;
  // What the declaration pass published of each expression of `block`'s
  // clocking event another unit asks this one to evaluate, in the order it
  // published them.
  [[nodiscard]] auto ClockingExpressionsOf(
      const slang::ast::ClockingBlockSymbol& block) const
      -> std::vector<const ScopePublicationRecord::ClockingExpression*>;
  // The identity the declaration pass reserved for a variable or net this
  // unit declares, which the walk building that declaration defines.
  [[nodiscard]] auto ReservedDataObject(const slang::ast::ValueSymbol& declared)
      const -> hir::StructuralDataObjectId;
  [[nodiscard]] auto LookupStructuralDataObjectBinding(
      const slang::ast::ValueSymbol& var) const
      -> std::optional<StructuralDataObjectBinding>;

  // The identity the declaration pass reserved for an interface port this unit
  // declares, which the walk building the port defines.
  [[nodiscard]] auto ReservedInterfacePort(
      const slang::ast::InterfacePortSymbol& port) const
      -> hir::InterfacePortId;

  // The same for the scope at `position` of those this unit's instance is
  // handed.
  [[nodiscard]] auto ReservedHandedScope(std::size_t position) const
      -> hir::InterfacePortId;

  // Defines in `into`, the scope built for `scope`, the member holding each
  // scope it is handed.
  void DefineHandedScopes(
      const slang::ast::Scope& scope, hir::StructuralScope& into) const;

  [[nodiscard]] auto LookupSubroutineBinding(
      const slang::ast::SubroutineSymbol& sym) const
      -> std::optional<SubroutineBinding>;

  // The subroutine this unit evaluates an expression of its own in, for
  // another unit that asks for the value because the expression names
  // declarations it cannot see: a name a view gives a computed value (LRM
  // 25.5.4), a port's default (LRM 23.2.2.4), a formal's default (LRM 13.5.3),
  // and an event of a clocking block's clocking event with its qualifier (LRM
  // 14.3). The identity is minted with every other structural identity so the
  // signature can name it before any body is lowered.
  [[nodiscard]] auto EvaluatorOf(const slang::ast::Expression& evaluated) const
      -> hir::StructuralSubroutineId;
  // The same, or nothing where this unit evaluates `evaluated` in no
  // subroutine of its own -- a formal's default of a method, whose class
  // evaluates it.
  [[nodiscard]] auto FindEvaluator(const slang::ast::Expression& evaluated)
      const -> std::optional<hir::StructuralSubroutineId>;

  // The type a port (LRM 23.2.2) or a name a view offers declares, which for
  // the name is the self-determined type of the expression it was written with
  // (LRM 25.5.4). A unit reading the name places its selects by that range, so
  // what crosses for it -- the value an evaluator returns, or the place a view
  // names -- has this type, whatever its expression yields.
  auto InternDeclaredType(const slang::ast::Symbol& holder)
      -> diag::Result<hir::TypeId>;

  // Interns this unit's record of a DPI-C import (LRM 35.4), classifying its
  // ABI projection on first sight and answering with the same id every later
  // time. Both the declaration walk and a call site reach an import through
  // here, so a unit that calls an import declared elsewhere holds an entry
  // identical to the declaring unit's, classified from the same declaration.
  auto EnsureForeignImport(const slang::ast::SubroutineSymbol& sym)
      -> diag::Result<hir::ForeignImportId>;

  // The instantiated scope of this unit a DPI-C import declaration sits in,
  // which a `context` import observes for the duration of its foreign call
  // (LRM 35.5.3); nothing for one a package or `$unit` declares, whose scope is
  // that namespace.
  [[nodiscard]] auto LookupForeignImportScope(
      const slang::ast::SubroutineSymbol& sym) const
      -> std::optional<ScopeFrameId>;

  // Pattern-bound identifiers (LRM 12.6). The declaration is the
  // `VariablePattern` node itself, so a reference resolves to that node's
  // `PatternId`, and the code holding the pattern declares no variable for it.
  void MapPatternVar(
      const slang::ast::PatternVarSymbol& sym, hir::PatternId pattern);
  [[nodiscard]] auto LookupPatternVar(const slang::ast::PatternVarSymbol& sym)
      const -> std::optional<hir::PatternId>;

  [[nodiscard]] auto LookupOwnedChildBinding(const slang::ast::Symbol& child)
      const -> std::optional<OwnedChildBinding>;
  // The identity the declaration pass gave a generate construct, or an
  // instance, of this unit; that pass gives one to every such child.
  [[nodiscard]] auto GenerateIdOf(const slang::ast::Symbol& construct) const
      -> hir::GenerateId;
  // The same for a loop generate, which is one construct however many blocks
  // it counted out, none included.
  [[nodiscard]] auto GenerateIdOf(
      const slang::ast::GenerateBlockArraySymbol& loop) const
      -> hir::GenerateId;
  [[nodiscard]] auto InstanceMemberIdOf(
      const slang::ast::Symbol& instance) const -> hir::InstanceMemberId;

  [[nodiscard]] auto LookupProcessBinding(
      const slang::ast::ProceduralBlockSymbol& proc) const
      -> std::optional<hir::ProcessId>;

  // Hands a structural scope the declarations minted for it, once.
  [[nodiscard]] auto TakeScopeDeclarations(const slang::ast::Scope& scope)
      -> ScopeDeclarations;

  // Runs `work` with the generate block `block` declared.
  template <typename Work>
  auto WithBlockDeclared(
      const slang::ast::GenerateBlockSymbol& block, Work work)
      -> std::invoke_result_t<Work&> {
    const BlockDeclaration declared(*this, block);
    return work();
  }

  // The routes gathered for `owner_frame`, the scope whose names take them and
  // which each of them is counted from, wherever its base lies. Handed over
  // once, when the scope is finished.
  auto RoutesOf(ScopeFrameId owner_frame) -> hir::ScopeRoutes&;
  auto TakeRoutesForFrame(ScopeFrameId owner_frame) -> hir::ScopeRoutes;

  // Which of the distinct clocking events named in `owner_frame`, by the scope
  // and by the code replicated with it, `event` is, numbered in the order each
  // was first named.
  auto NumberClockingEvent(ScopeFrameId owner_frame, const ClockingEvent& event)
      -> hir::ClockingEventId;
  [[nodiscard]] auto ClockingEventNumbered(
      ScopeFrameId owner_frame, hir::ClockingEventId id) const
      -> const ClockingEvent&;

  // `scope`, which `lowerer` builds as `frame`, holds the routes the names
  // read in it take, and so the selects those names write; until its routes
  // are taken, a select is lowered into it by its own lowerer.
  void BeginScope(
      ScopeFrameId frame, StructuralScopeLowerer& lowerer,
      hir::StructuralScope& scope);

  // The body a generate block stating `scope` is: one found before it where the
  // two state the same thing, and otherwise a new one. What a block compiles
  // to is what it states, so blocks stating alike are one body whichever
  // objects build them, and a copy found equal is dropped as soon as it is
  // found. The text of each body sorts the bodies so that a block is held
  // against only those that could equal it.
  auto InternBlockBody(hir::StructuralScope scope) -> hir::BlockBodyId;

  // The walk to `target` every route to a scope takes, each loop's block it
  // passes picked by `select_of`.
  [[nodiscard]] auto RouteSelecting(
      const WalkFrame& frame, const slang::ast::Scope& target,
      RouteOrigin origin, const LoopSelectOf& select_of)
      -> diag::Result<std::optional<ScopeRoute>>;

  // The select a route takes for each loop's block it passes: the one
  // `written`, a path a name read where `frame` stands, wrote for it; and for a
  // block it wrote none for, the value the loop's index stood at there -- a
  // block the front end resolved a name to, spending the select doing so, or
  // one a type was declared in, which fixes the block (LRM 23.6, 27.4). Each is
  // stored beside the routes it belongs to, once however many names write it.
  [[nodiscard]] auto LoopSelects(
      const WalkFrame& frame, std::span<const WrittenStep> written)
      -> diag::Result<LoopSelectOf>;

  // `select`, written for a loop's block by a name read where `frame` stands,
  // as the scope holding the name's route states it.
  [[nodiscard]] auto LoopSelect(
      const WalkFrame& frame, const slang::ast::Expression& select)
      -> diag::Result<hir::ExprId>;

  // The scope holding the routes of what is read where `frame` stands: the
  // structural scope a body -- a process, a subroutine, a class's method -- is
  // read from, as for the scope's own expressions.
  [[nodiscard]] auto RouteHolderOf(const WalkFrame& frame) const
      -> const ScopeUnderConstruction&;

  // The declaration pass of one structural scope (LRM 23.6 / 23.9 / 27):
  // before any executable body of the scope lowers, mint every declaration a
  // peer body may reference -- owned children (instance, generate construct),
  // subroutines, and every static variable a body of the scope writes,
  // wherever it writes it -- and give the scope its frame. A body or
  // sensitivity read then resolves any of them regardless of which body
  // lowered first. Registers no executable HIR. What the scope publishes is
  // recorded in the same walk, under the class an object of the scope is. A
  // generate block the scope holds is declared on its own, when a walk reaches
  // it, inside the scope holding it. The record opens on the open scopes and
  // stays there until the walk that opened it ends it.
  auto DeclareStructuralIdentities(const slang::ast::Scope& scope)
      -> DeclaredScope&;

  // The class an object of the structural scope `scope` is, by where the
  // scope stands in the unit: the unit's own scope, or a generate block under
  // the class of the scope holding its construct.
  [[nodiscard]] auto ClassPathOf(const slang::ast::Scope& scope) const
      -> support::DefPath;

  // The record of `scope`, or null where the scope is not declared or lowered
  // now.
  [[nodiscard]] auto FindDeclaredScope(const slang::ast::Scope& scope)
      -> DeclaredScope*;
  [[nodiscard]] auto FindDeclaredScope(const slang::ast::Scope& scope) const
      -> const DeclaredScope*;

  // The frame `scope` stands at while it is declared or lowered.
  [[nodiscard]] auto FindScopeFrame(const slang::ast::Scope& scope) const
      -> std::optional<ScopeFrameId>;

  // The same for a scope a walk stands in or encloses, which is open.
  [[nodiscard]] auto LookupScopeFrame(const slang::ast::Scope& scope) const
      -> ScopeFrameId;

  // The structural nesting a body declared in `scope` resolves outward names
  // against: every enclosing structural frame, outermost first. A class is a
  // scope of the name tree (LRM 23.9), so a body it declares reaches an
  // enclosing declaration the same way a process of the declaring scope does,
  // and this is what puts that scope at the start of the walk.
  [[nodiscard]] auto DeclaringScopeChain(const slang::ast::Scope& scope) const
      -> std::vector<ScopeFrameId>;

  // Whether a design element other than this unit lays `scope` out, a scope of
  // the design hierarchy, so that a body of this unit reaches it by a route
  // rather than by counting this unit's own scopes.
  [[nodiscard]] auto LaidOutByAnotherUnit(const slang::ast::Scope& scope) const
      -> bool;

  // How a body at `frame` reaches the instance `scope` is: by counting this
  // unit's scopes out where this unit lays it out around the body, and
  // otherwise by a route to its object -- from the body to a scope beside it in
  // this unit's instance, and to another instance only through an interface
  // port bound to it (LRM 6.18, 25.10) or to a scope enclosing the reader.
  [[nodiscard]] auto ReachInstance(
      const slang::ast::Scope& scope, const WalkFrame& frame, source::Span span)
      -> diag::Result<hir::InstanceReach>;

  // How a body at `frame` reaches what declares `covergroup`, where that tells
  // its type from others: the instance of the scope declaring it (LRM 6.22,
  // 19.3), or the run-time class of the class embedding it (LRM 8.25, 19.4);
  // nothing where the covergroup is one type for the whole program.
  [[nodiscard]] auto ReachDeclarer(
      const slang::ast::CovergroupType& covergroup, const WalkFrame& frame,
      source::Span span) -> diag::Result<std::optional<hir::DeclarerReach>>;

  // How a body at `frame` reaches the run-time class of `cls` (LRM 6.22, 8.25),
  // for a construction, a call of a method of the class itself, a cast toward
  // it, a static property of it, or a class declared there naming it; nothing
  // where the class has none. A body of a class with run-time classes a
  // namespace holds names it as one its own run-time class resolves. Any other
  // names one of instances as a run-time class the scope it stands in loads,
  // and one the program states by which it is.
  [[nodiscard]] auto RunTimeClassOf(
      const slang::ast::ClassType& cls, const WalkFrame& frame,
      source::Span span) -> diag::Result<std::optional<hir::RunTimeClassReach>>;

  // Has a body at `frame` load the run-time class of every specialization of
  // instances the text of `holder` names, a class or a scope of the design
  // hierarchy, so each is made with its static properties initialized whether
  // or not anything the text evaluates reaches it (LRM 8.25, 10.5).
  [[nodiscard]] auto LoadSpecializationsNamedIn(
      const slang::ast::Scope& holder, const WalkFrame& frame,
      source::Span span) -> diag::Result<void>;

  // How a body at `frame` names `cls` where it creates an object of it or casts
  // to it (LRM 8.7, 8.16): as one its own run-time class resolves, where the
  // specialization the body runs as settles it; otherwise its run-time class
  // where it has any; and nothing where the type of what the body creates or
  // casts says which it is.
  [[nodiscard]] auto ClassNamedBy(
      const slang::ast::ClassType& cls, const WalkFrame& frame,
      source::Span span) -> diag::Result<std::optional<hir::ClassReach>>;

  // `cls` where a body at `frame` leaves which class it is to the
  // specialization the body runs as (LRM 8.25): the body is code several of
  // them may share, and `cls` is of another unit and is none the body's own
  // class extends, whose layout the body relies on. Nothing where the body
  // names the class itself.
  [[nodiscard]] auto SettledBySpecialization(
      const slang::ast::ClassType& cls, const WalkFrame& frame,
      source::Span span) -> diag::Result<std::optional<NamedClass>>;

  // The method `method` of the class `cls`, one that runs on no object, as a
  // body at `frame` names it: where the specialization the body runs as settles
  // the class, by what that one method passes and awaits, and by the class
  // itself otherwise, as it is where the callee is told what called it.
  [[nodiscard]] auto StaticMethodOf(
      const slang::ast::ClassType& cls, hir::MethodId method,
      const WalkFrame& frame, source::Span span)
      -> diag::Result<hir::StaticMethodRef>;

  // The construction of an object of `cls` as a body at `frame` states it where
  // the specialization the body runs as settles the class, reading of the class
  // what its constructor passes. Nothing where the body names the class itself,
  // as it does where the constructor is told what called it.
  [[nodiscard]] auto ResolvedConstructionOf(
      const slang::ast::ClassType& cls, const WalkFrame& frame,
      source::Span span)
      -> diag::Result<std::optional<hir::ResolvedConstruction>>;

  // What `scope` published, in this unit's own identities: asked once the walk
  // lowering the scope has given every declaration it published its identity.
  // A scope this unit published nothing of -- a namespace unit's -- takes
  // none.
  [[nodiscard]] auto TakePublication(const slang::ast::Scope& scope)
      -> std::optional<hir::ScopePublication>;

  // Records the identity a declaration scope -- a structural scope being
  // declared, or a class -- minted for one of its procedural scopes, keyed by
  // the symbol slang records the scope as.
  void DeclareProceduralScope(
      const slang::ast::Symbol& symbol, const slang::ast::Scope& owner,
      hir::ProceduralScopeId scope);

  // The identity minted for `symbol`'s procedural scope. Every procedural scope
  // a name can reach is minted before any of its declaration scope's bodies
  // lower, so absence is a compiler-bug invariant -- which makes this a lookup
  // for a symbol the declaration scope being lowered is known to own, never a
  // test of whether it owns one.
  [[nodiscard]] auto LookupProceduralScope(
      const slang::ast::Symbol& symbol) const -> hir::ProceduralScopeId;

  // The identity minted for `symbol` together with the declaration scope that
  // minted it, or nothing where this unit minted none. A scope's identity
  // indexes its declaration scope's registry, so it means nothing without that
  // scope -- which is why a body naming a scope reads the two together: the
  // owner says whether the name stays inside this artifact and, if it does not
  // reach it directly, which scope a route to it lands on.
  [[nodiscard]] auto LookupMintedProceduralScope(
      const slang::ast::Symbol& symbol) const
      -> std::optional<MintedProceduralScope>;

  [[nodiscard]] auto NextScopeFrameId() -> ScopeFrameId;

  // Interns every class this unit holds -- a non-parameterized class as a
  // single entry, and each live specialization of a parameterized one the unit
  // holds as one. Runs before any body lowering so the unit's class registry
  // is complete before any reference resolves.
  auto InternOwnClassDeclarations() -> diag::Result<void>;

  // The storage a class declares: what an object of it holds, and what the
  // class itself keeps.
  struct ClassStorage {
    hir::DeclaredProperties properties;
    hir::DeclaredStaticProperties statics;
  };

  // The parts of the declaration of `cls`, a class of this unit, each read off
  // what the front end elaborated of it:
  // - the storage it declares (LRM 8.4, 8.9, 6.21);
  // - what a construction of it is entered with (LRM 8.7), none for an
  //   interface class;
  // - which behavior of its lineage answers each behavior of every interface
  //   class a value of it is also a value of (LRM 8.26.2);
  // - every member holding a position among its methods.
  auto DeclareStorage(const slang::ast::ClassType& cls, source::Span span)
      -> diag::Result<ClassStorage>;
  auto DeclareConstructor(const slang::ast::ClassType& cls, source::Span span)
      -> diag::Result<std::optional<hir::DeclaredConstructor>>;
  auto DeclareConformance(const slang::ast::ClassType& cls, source::Span span)
      -> diag::Result<std::vector<hir::ConformingBehavior>>;
  auto DeclareMethods(const slang::ast::ClassType& cls, source::Span span)
      -> diag::Result<hir::DeclaredMethods>;

  // One member of `cls` among its methods: a method it defines, or a pure
  // virtual prototype's subroutine; the method evaluating the default of
  // `formal`, which `method` declares (LRM 13.5.3); and a constraint block (LRM
  // 18.5).
  auto DeclareMethod(
      const slang::ast::ClassType& cls,
      const slang::ast::SubroutineSymbol& method, bool is_pure,
      source::Span span) -> diag::Result<hir::DeclaredMethod>;
  auto DeclareDefaultEvaluator(
      const slang::ast::ClassType& cls,
      const slang::ast::SubroutineSymbol& method,
      const slang::ast::FormalArgumentSymbol& formal, source::Span span)
      -> diag::Result<hir::DeclaredMethod>;
  auto DeclareConstraintBlock(
      const slang::ast::ClassType& cls,
      const slang::ast::ConstraintBlockSymbol& block, source::Span span)
      -> diag::Result<hir::DeclaredMethod>;

  // How a member overriding the behavior `introducing` introduced is
  // dispatched. Which class introduced it is found once, along the lineage as
  // the front end resolved it, and published, so a unit reading the member
  // reads the answer.
  auto OverrideOf(
      const slang::ast::Symbol& introducing, bool is_pure, source::Span span)
      -> diag::Result<hir::MethodDispatch>;

  // Interns every enumeration, unpacked structure and unpacked union a
  // declaration of this unit states outside a body, in the same scopes classes
  // are declared in, so the type -- and with it what it declares and the
  // operations its declaration brings -- is in the unit that declares it
  // whatever the unit's bodies use.
  auto InternOwnTypeDeclarations() -> diag::Result<void>;

  // States the typespec of every typedef this unit declares outside a body.
  void DescribeOwnTypedefs();

  // A class whose declarations are settled and whose bodies are not. A class
  // body names what encloses the class the way any other body does, so it
  // lowers once every structural scope has bound its own declarations; what is
  // carried here is what the declaration half already settled.
  struct PendingClassBody {
    const slang::ast::ClassType* cls = nullptr;
    hir::ClassId id;
    const slang::ast::Scope* replicating_scope = nullptr;
    source::SpanId declared_at;
    hir::FixedName fixed_name;
    // The position of every method, each defined as its body lowers.
    base::Registry<hir::SubroutineDecl, hir::MethodId> methods;
    // Held by pointer because its identity is its address: the procedural
    // scopes a body may name are minted into it in the declaration half and
    // looked up by the registry they belong to, so it may not move between the
    // two halves.
    std::unique_ptr<
        base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>>
        procedural_scopes;
    // Every member of the class holding a method position, kept by the unit's
    // cache of them, which outlives the body.
    const ClassMethods* members = nullptr;
  };

  // Lowers the code of every class `scope` replicates -- each method, the
  // constructor, and every property initializer -- and hands the scope each
  // class with its code. Called while that scope is lowered, so a class body
  // has the reach a process of the scope has. A member holding what is not yet
  // supported is reported, and the class's other members are still lowered.
  auto PopulateClassBodiesReplicatedBy(const slang::ast::Scope& scope)
      -> hir::ReplicatedClasses;
  auto PopulateClassBody(PendingClassBody& pending) -> hir::ClassDecl;

  // Requires every class this specialization elaborated to have its code in
  // a scope once its scopes are lowered. Each is replicated by a structural
  // scope, which lowers its code; a block instance no body was lowered from
  // replicates only classes the block it shares a body with holds the code of.
  void RequireEveryClassBodyLowered() const;

  // Marks the class `cls` as one this unit reads, not only names: the
  // declaration phase meets classes whose objects the unit makes, whose
  // run-time classes a cast asks about, and whose methods it calls -- the
  // coverage library's -- and the classes its own extend and implement, off
  // which what answers an interface class's behaviors is read (LRM 8.26.5),
  // while other units' signatures are not yet reachable, so their declarations
  // are read once every body has lowered.
  void ReadDeclarationLater(hir::ClassId cls);
  void ReadPendingDeclarations();
  // Takes what each declared type this unit has named since this was last
  // asked declares, which a later layer reads off the unit rather than off the
  // declaring one. A question the unit's types answer about themselves -- how
  // wide a value is, where a member lies -- reads those definitions, so the
  // body phase asks this before putting one.
  void ReadTypeDefinitions();
  // Reads, as the unit published it, the declaration of every class and
  // covergroup of the unit this lowering entered.
  auto ReadOwnDeclarations() -> diag::Result<void>;

  // Builds a HIR Expr referring to the data `route` navigates to.
  // `owner_frame` is the frame whose routes hold it.
  auto MakeRoutedMemberRef(
      ScopeFrameId owner_frame, hir::ValueRoute route, source::SpanId span)
      -> hir::Expr;
  // The storage `route` reaches, as what a wait watches.
  auto RoutedMemberCell(ScopeFrameId owner_frame, hir::ValueRoute route)
      -> hir::RoutedValueRef;

  // The reference to `value`, named at `span`, over a route the caller derived:
  // the route says how the reader reaches it, and what the route ends at
  // follows from the route alone.
  [[nodiscard]] auto MakeRoutedValueRef(
      const slang::ast::ValueSymbol& value, ScopeFrameId owner_frame,
      ScopeRoute route, source::Span span) -> diag::Result<hir::RoutedValueRef>;

  // The reference to the object `route` reaches. Reaching an object across an
  // instance boundary seals like reaching a cell there: the route runs once at
  // elaboration and what it lands on is read directly after, so a caller
  // holding this reaches the object with no traversal of its own.
  [[nodiscard]] auto MakeRoutedObjectRef(
      ScopeFrameId owner_frame, ScopeRoute route, hir::TypeId object_type)
      -> hir::RoutedObjectRef;

  // The reference to the name `name` a view of the interface class
  // `scope_class` defines as `place`, on the instance `route` reaches: each
  // part is reached over a route of its own, sealed as any other is.
  [[nodiscard]] auto MakeRoutedViewPlaceRef(
      ScopeFrameId owner_frame, const ScopeRoute& route,
      hir::ScopeClassId scope_class, hir::PublishedViewNameId name,
      const hir::ViewDefinedPlace& place) -> hir::RoutedViewPlaceRef;

  // What a `disable` naming `target` by `reference` terminates (LRM 9.6.2,
  // 23.6). A target the body's own declaration scope declares is named by its
  // identity there. Any other is reached over a route: where this unit lays
  // out the scope that declares `target`, to that scope, carrying its identity
  // for the block; otherwise to the scope of another unit declaring it, naming
  // the position that scope published it at. Nothing where nothing of the
  // design is named: a task a connected module leaves undefined.
  [[nodiscard]] auto DisableTargetOf(
      const WalkFrame& frame, const slang::ast::Symbol& target,
      const slang::ast::HierarchicalReference& reference, source::Span span)
      -> diag::Result<std::optional<hir::DisableTarget>>;

  // The same, for a name whose start is already known.
  [[nodiscard]] auto DisableTargetFrom(
      const WalkFrame& frame, const slang::ast::Symbol& target,
      const RouteOrigin& origin, source::Span span)
      -> diag::Result<hir::DisableTarget>;

  // Where a declaration's cell lives, as this unit reaches it. One answer
  // serves every consumer of a reference -- reading it, writing it, and waiting
  // on it changing -- so no consumer can make one symbol a value to itself and
  // a signal to the next. A cell on an instance resolves to a route from the
  // reader to it; one a namespace unit owns, having
  // no instance to route through, resolves to its name across the boundary.
  //
  // The caller states that the name denotes storage, by having classified it,
  // so there is no answer here for a name that denotes something else. A route
  // this compiler does not yet build is a refusal rather than an answer: it is
  // a property of the compiler rather than of the name.
  [[nodiscard]] auto ResolveValueTarget(
      const WalkFrame& frame, const slang::ast::ValueSymbol& value,
      RouteOrigin origin, source::Span span) -> diag::Result<hir::ValueTarget>;

  // The value a name denotes, where elaboration fills that value rather than
  // having folded it: a loop generate's index (LRM 27.4), and a parameter
  // each object built from one scope holds a value of -- a
  // generate block's, or a unit's that its instance is handed or works out
  // from what it is handed (LRM 23.10.2). The front end spells each as a
  // constant, so what separates them from an ordinary one is that this unit
  // declared somewhere to put it. Absent for every other name, including one of
  // another unit, whose own lowering answered this for itself, and one every
  // object of the unit holds alike, which is read as its value.
  [[nodiscard]] auto NameFilledDuringElaboration(
      const slang::ast::Symbol& named) const -> const slang::ast::ValueSymbol*;

  // Whether a read of `param` reads a cell rather than a folded value. It does
  // where this unit declares `param` and each object built from the declaring
  // scope holds a value of its own, since a name reaches it there as it
  // reaches a variable. One the specialization of its unit fixes folds
  // instead, and so does one of this unit's that every object of it holds
  // alike, and one of another instance, which this body reads as the constant
  // it settled to.
  [[nodiscard]] auto ReadsParameterFromCell(
      const slang::ast::ValueSymbol& param) const -> bool;

  // Whether `param` is one of this unit's own that every object of the unit
  // holds alike, as far as the body phase has been told.
  [[nodiscard]] auto HeldAlike(const slang::ast::ValueSymbol& param) const
      -> bool;

  // Where the code standing at `frame` reads the value parameter `param` of
  // the specialization it runs as (LRM 8.25), or nothing where it reads the
  // value itself: every specialization of the unit holds it alike, the code is
  // of no specialization or `param` is not the specialization's own, or the
  // value is an unpacked aggregate, which no specialization states as data.
  [[nodiscard]] auto ResolvedValueOf(
      const WalkFrame& frame, const slang::ast::ValueSymbol& param) const
      -> std::optional<hir::ResolvedValueId>;

  // Where a static class property's cell lives (LRM 8.9). It belongs to the
  // type rather than to any object of it, so it is reached without a receiver,
  // and how many such cells exist follows from what replicates the class
  // declaration: one a design element's scope replicates is a cell of that
  // scope's instance, reached by a route like any of its declarations. Separate
  // from the resolution above because the caller knows which of the two it is
  // asking about, having classified the name.
  [[nodiscard]] auto ResolveStaticPropertyTarget(
      const WalkFrame& frame, const slang::ast::ClassPropertySymbol& prop,
      source::Span span) -> diag::Result<hir::ValueTarget>;
  // The same for a static of `owner_class`, named `name` within it: a static
  // property, or a static variable one of its methods declares (LRM 6.21),
  // which is storage of the class in the same way.
  [[nodiscard]] auto ResolveClassStatic(
      const WalkFrame& frame, const slang::ast::ClassType& owner_class,
      const support::QualifiedName& name, source::Span span)
      -> diag::Result<hir::ValueTarget>;

  // The walk below on the way to `name`, which `span` names, refused where no
  // route reaches the scope.
  [[nodiscard]] auto RouteToScopeOrRefuse(
      const WalkFrame& frame, const slang::ast::Scope& target,
      RouteOrigin origin, std::string_view name, source::Span span)
      -> diag::Result<ScopeRoute>;

  // How this reader reaches `target`, a scope elsewhere on the elaborated
  // hierarchy, from `origin`: the base it anchors at and the descent from
  // there, with each step typed where this unit declares what it lands on and
  // resolved against what the scope above it published where it does not.
  // Empty when no route reaches the scope, never a compiler-bug invariant --
  // either the walk found a target form this unit cannot yet express, or the
  // scope sits in a namespace unit, which has no instance and so nothing on the
  // object tree a route could walk to at all. An error is a select the name
  // wrote that did not lower.
  [[nodiscard]] auto RouteToScope(
      const WalkFrame& frame, const slang::ast::Scope& target,
      RouteOrigin origin) -> diag::Result<std::optional<ScopeRoute>>;

  // Where a name written in this unit starts: at the enclosing scope it landed
  // in, where it leaves the unit's instance upward, and at the reader for a
  // name that does not and for every name a namespace unit writes, since a
  // namespace has no instance to leave.
  // The name is `found`, reached by `written`, the path the source wrote to it,
  // empty for a name written plainly; how it was spelled decides nothing.
  [[nodiscard]] auto StartOf(
      const WalkFrame& frame, const slang::ast::Symbol& found,
      const slang::ast::HierarchicalReference& written) -> RouteOrigin;

  // The same for a name written within the sequence and property instances
  // `around`.
  [[nodiscard]] auto StartWithin(
      const WalkFrame& frame, std::span<const ExpansionInstance> around,
      const slang::ast::Symbol& found,
      const slang::ast::HierarchicalReference& written) -> RouteOrigin;

  // The events the clocking event of another instance's clocking block stands
  // for (LRM 14.3, 9.4.2.1), as that instance published them: each a call of
  // what it evaluates for the block, on the object the block's instance is,
  // waited on at the members it reads, and qualified by a call where the block
  // wrote a qualifier.
  [[nodiscard]] auto PublishedClockingEntries(
      const WalkFrame& frame, const ClockOfAnotherInstance& clock,
      source::Span span) -> diag::Result<std::vector<hir::EventEntry>>;

  // The class the unit of the instance holding `scope` published that scope
  // as, recorded in this unit -- this unit's own included.
  [[nodiscard]] auto PublishedClassOf(const slang::ast::Scope& scope)
      -> hir::ScopeClassId;

  // Which class that is, without recording it: that unit and where in it the
  // scope stands.
  [[nodiscard]] auto PublishedClassKeyOf(const slang::ast::Scope& scope) const
      -> hir::ScopeClassKey;

  // Where the scope holding the loop generate construct `loop` published it:
  // that scope's class, and the loop's position among its loops (LRM 27.4).
  [[nodiscard]] auto PublishedLoopOf(
      const slang::ast::GenerateBlockArraySymbol& loop)
      -> std::pair<hir::ScopeClassId, hir::PublishedLoopId>;

  // A route starting where `scope` stands for this reader: `scope` is an
  // instance's body or a generate block outside the reader, and the route
  // starts at the scope enclosing the reader that is an object of the same
  // class past as many of them as stand between the two, or past the topmost
  // of them at a top-level instance of it.
  [[nodiscard]] auto StartInEnclosing(const slang::ast::Scope& scope)
      -> RouteStart;

  // How this reader reaches `scope`, an instance whose types it names (LRM
  // 6.22), by a route to its object. Nothing where it reaches no object of it.
  [[nodiscard]] auto RouteToInstance(
      const WalkFrame& frame, const slang::ast::Scope& scope)
      -> diag::Result<std::optional<ScopeRoute>>;

  // The route through each member of `path` in turn, the first a member of this
  // unit's own instance, and then down to `target`.
  [[nodiscard]] auto RouteThroughMembers(
      const WalkFrame& frame, const ThroughMembers& path,
      const slang::ast::Scope& target)
      -> diag::Result<std::optional<ScopeRoute>>;

  // The step `hop` is where the scope it is taken from is this unit's own, so
  // what stands for the instance there is `member`, which this unit declares.
  [[nodiscard]] auto ThroughOwnMember(
      hir::InterfacePortId member, const InstanceHop& hop) -> DeclaredHop;

  // Whether `target`, a scope enclosing this reader that declares a subroutine
  // it calls, is the reader's own scope, whose identity for the subroutine the
  // reader may name; any other is reached through what it published.
  [[nodiscard]] auto IsOwnScope(
      const WalkFrame& frame, const slang::ast::Scope& target) const -> bool;

  // A set of accesses as the static prefixes naming what each reaches -- the
  // reads a wait watches, or the writes an implicit list leaves out and the run
  // orders by. What each access contributes follows from what its name
  // denotes: a value fixed before simulation starts contributes nothing, so a
  // constant read alongside a signal leaves only the signal watched (LRM
  // 9.2.2.2.1). An access this compiler cannot name is refused, because a
  // process that does not wake answers wrongly and shows nothing.
  //
  // An access to part of a bit vector names that part as the source selected
  // it, lowered by `lowerer` into the arena `frame` adds to, so an index that
  // is a value each construction is given stays that value.
  [[nodiscard]] auto StaticPrefixesOf(
      ExprLowerer& lowerer, const std::vector<AccessedPart>& accesses,
      const WalkFrame& frame) -> diag::Result<std::vector<hir::StaticPrefix>>;

  // The same for the accesses of `operand`, an expression lowering already
  // added as `signal`: a part whose select is `operand` itself is named by
  // `signal` rather than by a second lowering, so a reader can tell the part is
  // the operand, and its reader is told of `edge` of it -- the edge a wait on
  // the operand waits for (LRM 9.4.2), or any change.
  [[nodiscard]] auto StaticPrefixesOf(
      ExprLowerer& lowerer, const std::vector<AccessedPart>& accesses,
      const WalkFrame& frame, const slang::ast::Expression& operand,
      hir::ExprId signal, support::EventEdge edge)
      -> diag::Result<std::vector<hir::StaticPrefix>>;

  // The descent from the scope class `from` records, which stands for the scope
  // `from_scope` of another unit, down to `to`, which stands in it: every hop
  // resolved against what the scope above it published. Empty where `to` does
  // not stand in `from_scope`, a scope on the way published nothing the
  // descent names, or `select_of` gives no select for a loop's block on it.
  [[nodiscard]] auto DescendPublished(
      hir::ScopeClassId from, const slang::ast::Scope& from_scope,
      const slang::ast::Scope& to, const LoopSelectOf& select_of)
      -> std::optional<PublishedDescent>;

 private:
  // A generate block's declaration, held for as long as this lives. A block's
  // declarations are read only by walks inside it, and every other reader
  // reaches the block through what the scope holding it published.
  class BlockDeclaration {
   public:
    BlockDeclaration(
        UnitLowerer& lowerer, const slang::ast::GenerateBlockSymbol& block)
        : lowerer_(&lowerer) {
      lowerer.DeclareStructuralIdentities(block);
    }
    ~BlockDeclaration() {
      lowerer_->declared_scopes_.pop_back();
    }
    BlockDeclaration(const BlockDeclaration&) = delete;
    auto operator=(const BlockDeclaration&) -> BlockDeclaration& = delete;
    BlockDeclaration(BlockDeclaration&&) = delete;
    auto operator=(BlockDeclaration&&) -> BlockDeclaration& = delete;

   private:
    UnitLowerer* lowerer_;
  };

  // The declaration itself, whichever phase runs it, answering whether it
  // declared. Each generate block's class goes to `block_classes` where there
  // is one, and is kept in the signature where there is none.
  auto DeclareOwn(const BlockClassConsumer* block_classes) -> bool;

  // The body phase's work, once what it reads of other units is in hand.
  auto LowerOwnBodies(Bodies& implementations) -> std::optional<hir::Lowering>;

  // Runs `work`, one phase of this lowering, with what it reports going into
  // `sink`. What it reports, and the compiler's own failure while it runs,
  // stand at pieces of source only this lowering's spans read, so they are
  // read here, and that failure stops here as the unit's own.
  template <typename Work>
  auto RunPhase(diag::DiagnosticSink& sink, Work work)
      -> std::invoke_result_t<Work>;

  // Whether `scope` stands in an instance other than the one this unit's body
  // was elaborated for; a namespace's scope stands in none.
  [[nodiscard]] auto StandsInAnotherInstance(
      const slang::ast::Scope& scope) const -> bool;

  // Derives what this unit publishes from its own declarations: the object an
  // instance of it is and the class each generate block it elaborates is, each
  // with a member per declaration another unit may name, and one entry per
  // port, whose parts the instantiating unit's connections are consumed in step
  // with. Every type is interned by this unit and then taken
  // into the signature's own pool, so what leaves stands on its own.
  auto PublishSignature(const BlockClassConsumer* block_classes)
      -> diag::Result<void>;

  // Records as a driven variable each variable of this unit whose one
  // continuous assignment in this unit's text gives it the whole of another
  // object of its type, unchanged and with no delay: an `assign` naming it
  // whole, or the output port of an instance the unit makes connected to it
  // (LRM 10.3.2, 23.3.3). Run once the unit's ports are read.
  void FindVariablesAssignedWhole();

  // Derives what this unit publishes about each class of the source language it
  // declares: the properties another unit may name, in the order that fixes
  // their slots, and the behaviors the class introduces, in the order that
  // fixes their ordinals. Every class is already minted when this runs, so this
  // reads the unit's own declarations rather than the frontend's tree. Each
  // covergroup it declares is published beside them, as what the step to MIR
  // makes its class from (LRM 19.3).
  auto PublishTypeSignatures() -> diag::Result<void>;
  // The definition of each enumeration, unpacked structure and unpacked union
  // this unit declares and has interned so far, into the signature, for a unit
  // naming one to take; each is published once however often this runs.
  void PublishTypeDefinitions();
  // The value of each value parameter this namespace declares, for a unit
  // reading one by name to fold. One whose value no constant of this compiler
  // states is left out, and a reader of it refuses it as a reader of this
  // unit's own would.
  void PublishParameterValues();

  // Derives what this unit publishes of its namespace: each subroutine it
  // declares and each variable it keeps (LRM 26.3, 6.21). A design element
  // declares none another unit reaches by name alone, so it publishes none
  // here.
  auto PublishNamespace() -> diag::Result<void>;

  // The instance bound to the interface port `port` that `scope` stands in or
  // is the body of, or nothing where it stands in none of them.
  [[nodiscard]] auto BoundInstanceHolding(
      const slang::ast::InterfacePortSymbol& port,
      const slang::ast::Scope& scope) -> std::optional<BoundInstance>;

  // The hops a name written along `written` takes from `from` down to `to`: at
  // each interface port the path passes, from the scope declaring the port onto
  // the instance bound to it (LRM 25.3). Nothing where the path does not lead
  // there, or passes a scope no route walks.
  [[nodiscard]] auto NamedHopsAlong(
      const slang::ast::Scope& from, std::span<const WrittenStep> written,
      const slang::ast::Scope& to, const LoopSelectOf& select_of)
      -> std::optional<std::vector<DescentHop>>;

  // `route` taken on through `hops`. Nothing where a hop names nothing the
  // scope it stands on published.
  [[nodiscard]] auto ExtendRoute(ScopeRoute route, std::span<DescentHop> hops)
      -> std::optional<ScopeRoute>;

  // The descent `hops` state from wherever it starts, `standing`, resolving
  // each hop this unit declares nothing about against what the scope standing
  // above it published, and stating which scope the whole of it lands on. Both
  // follow the descent forward, since which scope stands at a hop is what every
  // hop before it decided. The hops this unit declares come first. Nothing
  // where a hop names nothing that scope published, which a name the front end
  // resolved reaches only where the design publishes less than it declares.
  [[nodiscard]] auto DescendFrom(
      RoutePlace standing, std::span<DescentHop> hops)
      -> std::optional<Descent>;

  // The part of a descent that steps through published scope classes, from the
  // one `standing` records: each hop resolved against what the class standing
  // above it published.
  [[nodiscard]] auto DescendPublishedFrom(
      hir::ScopeClassId standing, std::span<NamedHop> hops)
      -> std::optional<PublishedDescent>;

  // A name a modport offers, reached from one place a read started: what the
  // interface published it as, and a watch of the whole of each member a
  // change to it is a change to.
  struct ObservedViewName {
    const hir::ViewDefinedName* meaning = nullptr;
    std::vector<hir::StaticPrefix> members;
  };

  // What a process waiting at `span` on a name a modport offers observes, each
  // member reached the way the interface was, from `origin` (LRM 25.5.4). The
  // name is no storage of its own, so nothing waits on it directly.
  auto ObservedThroughModport(
      const slang::ast::ModportPortSymbol& offered, const WalkFrame& frame,
      RouteOrigin origin, source::Span span) -> diag::Result<ObservedViewName>;

  // The route of the use of a name designating storage that `expr` is, or
  // selects from.
  [[nodiscard]] auto ViewPlaceRouteOf(const WalkFrame& frame, hir::ExprId expr)
      -> const hir::ViewPlaceRoute&;

  // A watch of the whole of each of `members`, which the scope of class
  // `scope_class` published, on the object `route` reaches.
  auto WholeMembersAlong(
      const WalkFrame& frame, const ScopeRoute& route,
      hir::ScopeClassId scope_class,
      std::span<const hir::PublishedMemberId> members)
      -> std::vector<hir::StaticPrefix>;

  // Where each of `names`, the names a read was reached by, starts: once per
  // name leaving the reader's instance or passing a generate block or an
  // interface port, which reaches a different place from each object, and at
  // the reader, once, for every other name that stays inside it, as for a read
  // put together with no names at all.
  [[nodiscard]] auto StartsOfNames(
      const WalkFrame& frame,
      std::span<const slang::ast::Expression* const> names)
      -> std::vector<RouteOrigin>;

  // The cells a read of `target` reaches, once each: one per place the names
  // it was reached by start from.
  [[nodiscard]] auto CellsReachedBy(
      const WalkFrame& frame, const slang::ast::ValueSymbol& target,
      std::span<const slang::ast::Expression* const> names, source::Span span)
      -> diag::Result<std::vector<hir::ValueTarget>>;

  // The static prefixes a set of accesses names, with `parts_of` saying which
  // parts of a bit vector an access of one reaches and `declared_by` which
  // variable of the accessing body a name binds, where it binds one.
  template <typename PartsOf, typename DeclaredBy>
  auto StaticPrefixesWith(
      const std::vector<AccessedPart>& accesses, const WalkFrame& frame,
      PartsOf parts_of, DeclaredBy declared_by)
      -> diag::Result<std::vector<hir::StaticPrefix>>;

  // The reader-relative route to a cell in an instantiated scope: a count of
  // parent edges when the target sits on the reader's own scope or one
  // enclosing it in this unit, then a descent through children this unit
  // declares and through what each scope of another unit published.
  [[nodiscard]] auto TranslateReferenceRoute(
      const WalkFrame& frame, const slang::ast::ValueSymbol& value,
      RouteOrigin origin, source::Span span)
      -> diag::Result<hir::RoutedValueRef>;

  // What `route` reaches: a member the scope it landed on published, or this
  // unit's own declaration where it stays in this unit's layout.
  [[nodiscard]] auto ResolveRouteTarget(
      const slang::ast::ValueSymbol& value, const ScopeRoute& route,
      source::Span span) -> diag::Result<hir::DataLeaf>;

  // Declares, as data objects of the scope being declared, each static
  // variable `block` writes and each constant it writes whose value differs
  // between the objects built from this unit, and recurses into the blocks
  // nested in it, leaving out what a left-out assertion holds. A body declares
  // none of them; the scope defines each.
  //
  // Each one a name reaches -- `within`, the path `block` stands at, has no
  // unnamed step (LRM 23.9) -- is published as a declaration of that path, and
  // so is every one a namespace holds, whose statics are program storage the
  // declaration names; each named block below is what a `disable` of it ends
  // (LRM 9.6.2).
  void DeclareProceduralStatics(
      const slang::ast::Scope& block, DeclaredScope& into,
      const support::DefPath& within);
  // The same for one block standing at `around`: its own step on the path,
  // and the block as a `disable` target where a name reaches it.
  void DeclareBlockStatics(
      const slang::ast::StatementBlockSymbol& block, DeclaredScope& into,
      const support::DefPath& around);

  // The identities one member of a scope brings, minted into the scope's
  // record `into`, with what of it the scope publishes.
  void DeclareMemberIdentities(
      const slang::ast::Symbol& member, DeclaredScope& into);
  void DeclareConditionalGenerate(
      const slang::ast::GenerateBlockSymbol& block, DeclaredScope& into) const;
  void DeclareSubroutine(
      const slang::ast::SubroutineSymbol& sub, DeclaredScope& into);
  void DeclareExternSubroutine(
      const slang::ast::MethodPrototypeSymbol& prototype, DeclaredScope& into);
  void DeclareProceduralBlock(
      const slang::ast::ProceduralBlockSymbol& proc, DeclaredScope& into);

  // Publishes the class of each generate block `scope` holds and of theirs in
  // turn, each declared and let go before the next, then the class of `scope`,
  // whose record is open, where no scope of that class is published yet. A
  // block's class goes to `block_classes` where there is one.
  auto PublishScopeClasses(
      const slang::ast::Scope& scope, hir::TypeImporter& importer,
      hir::PublishedDesignElement& element,
      const BlockClassConsumer* block_classes) -> diag::Result<void>;
  // The generate blocks `scope` holds that the elaboration built, in the order
  // the source wrote their constructs.
  [[nodiscard]] auto BlocksBuiltIn(const slang::ast::Scope& scope) const
      -> std::vector<const slang::ast::GenerateBlockSymbol*>;

  // The class `scope` is an object of, in this unit's own types: what it
  // declares, which every scope of that class declares alike.
  auto PublishScopeClass(const slang::ast::Scope& scope)
      -> diag::Result<hir::ScopeClassSignature>;

  // The class `cls` of another unit as that unit published it, in the
  // identities of `signature`, which holds it.
  struct PublishedClass {
    const hir::UnitSignature* signature;
    const hir::ClassDeclaration* declaration;
  };
  [[nodiscard]] auto PublishedClassOf(hir::ClassId cls) const -> PublishedClass;

  // The method `method` of the class `cls` of another unit, and the constructor
  // of `cls`, among those `resolved` holds, each with what evaluates each
  // default it has (LRM 13.5.3).
  auto ResolveMethod(
      ResolvedBySpecialization& resolved, const NamedClass& cls,
      hir::MethodId method) -> hir::ResolvedMethodId;
  auto ResolveConstructor(
      ResolvedBySpecialization& resolved, const slang::ast::ClassType& cls,
      const NamedClass& named, source::Span span)
      -> diag::Result<hir::ResolvedMethodId>;
  // The class `declaring` identifies among `cls` and what it extends, as the
  // specialization whose class is `naming` names it.
  auto NamedInLineage(
      const slang::ast::ClassType& naming, const slang::ast::ClassType& cls,
      hir::ClassId declaring, source::Span span) -> diag::Result<NamedClass>;
  // The static property `name` of the class `cls` of another unit among those
  // `resolved` holds.
  auto ResolveStatic(
      ResolvedBySpecialization& resolved, const NamedClass& cls,
      const support::QualifiedName& name) -> hir::ResolvedStaticId;

  // The name of what the program states of the run-time classes of `cls` (LRM
  // 8.25): the one it has, where it is a type of no instance, and otherwise the
  // pattern of those it has. Nothing where the program states none.
  [[nodiscard]] auto StatedRunTimeClassNameOf(const slang::ast::ClassType& cls)
      const -> std::optional<hir::StatedRunTimeClassName>;
  // The run-time class of `cls` as the specialization whose class is `naming`,
  // which a namespace holds, names it from its own instances (LRM 6.22, 8.25);
  // nothing where `cls` has none.
  [[nodiscard]] auto RunTimeClassNamedBy(
      const slang::ast::ClassType& naming, const slang::ast::ClassType& cls,
      source::Span span)
      -> diag::Result<std::optional<hir::RunTimeClassReference>>;
  // What the specialization states of each class, method and static property
  // `resolved` holds, at its position.
  void StateResolved(
      const ResolvedBySpecialization& resolved,
      hir::StatedRunTimeClass& stated) const;

  // A published callable as this unit's own types state it.
  auto PublishedCallableOf(const ScopePublicationRecord::Callable& callable)
      -> diag::Result<hir::SubroutinePrototype>;

  // What the identity walk recorded for `scope`.
  [[nodiscard]] auto PublicationOf(const slang::ast::Scope& scope) const
      -> const ScopePublicationRecord&;

  // Hands `visit` every declaration outside a body this unit holds, each before
  // anything inside it: its home, what the home declares, and what a runtime
  // library class it holds declares.
  template <typename Visit>
  auto WalkOwnDeclarations(Visit& visit)
      -> std::invoke_result_t<Visit&, const slang::ast::Symbol&>;

  // Whether `scope` is the scope this unit is lowered from or sits inside it.
  [[nodiscard]] auto Holds(const slang::ast::Scope& scope) const -> bool;

  // Whether the code is the same whichever specialization of its unit it is of,
  // and so whichever class each handle it only holds is of. It is not where it
  // states which it is, nor where it holds a value of any type, which keeps the
  // type it was given with it (LRM 15.4.9).
  [[nodiscard]] auto IsCodeOfAnySpecialization() const -> bool;

  // Whether anything builds an object of the scope this lowering is made for:
  // not of a virtual interface instance, or of one inside it.
  [[nodiscard]] auto BuildsObjects() const -> bool;

  // The unit's own scope, and how its objects build their children; nothing
  // where a member of it was refused.
  auto LowerOwnScope() -> std::optional<BuiltScope>;

  LoweringFacts facts_;
  // The scope whose declarations this unit holds.
  const slang::ast::Scope* home_;
  // The scope this unit's root stands for: `home_` itself, or for a
  // free-standing specialization the package or `$unit` scope declaring its
  // generic, under which its code is lowered so that its bodies reach that
  // scope's names as the scope's own bodies do. Such a unit holds none of the
  // scope's own members.
  const slang::ast::Scope* scope_;
  // What the read and write analysis finds of the nodes this lowering asks of,
  // which goes with it. Asking is a query whose answer is kept, so it answers
  // through a lowerer read as constant.
  mutable SensitivityAnalyzer sensitivity_;
  // What the body reaches outside itself, which is everything the lowering
  // learns of the instance it was elaborated for.
  Environment environment_;
  // The parameters every object of the unit holds alike, which the body phase
  // reads as their values; unset until it starts, so nothing the declaration
  // phase publishes can depend on what other instances of the unit are handed.
  const ParametersHeldAlike* held_alike_ = nullptr;
  // Where the phase running reports what it refuses or warns of; unset outside
  // one.
  diag::DiagnosticSink* sink_ = nullptr;

  hir::CompilationUnit unit_;
  // The types of `unit_` whose declarations' definitions it has taken.
  base::IdRange<hir::TypeId> types_defined_{0};
  // What numbers the pieces of source `unit_` names, each within its owner.
  source::SpanTableBuilder numbering_;
  // Each block body of `unit_`, by the fingerprint of what it holds, which
  // sorts them so a block is held against only those that could equal it.
  std::map<stable_hash::Fingerprint, std::vector<hir::BlockBodyId>>
      block_bodies_by_identity_;
  // The specialization this unit is lowered as.
  std::string lowering_;
  // Which specialization of a generic class (LRM 8.25) this lowering is of,
  // where its unit is of those publishing alike.
  hir::SpecializationName specialization_;
  // Whether the code states which specialization it is of.
  bool states_specialization_ = false;
  // What the program states of the run-time classes it has, filled in as the
  // bodies of its classes are lowered and handed out with the lowering.
  hir::StatedRunTimeClasses run_time_classes_;

  // What this unit publishes, built by the declaration phase and moved out
  // before any body lowers.
  hir::UnitSignature signature_;
  std::optional<hir::NamespaceValues> values_;
  // What the design's units publish, for the body phase alone. The declaration
  // phase has none, which is what makes "a declaration reads only its own unit"
  // a property of the code rather than a discipline.
  std::optional<hir::SignatureReader> signatures_;
  // What the body phase read of other units, handed out with the lowering.
  hir::SignatureReads reads_;
  // What each signature this unit has read out of became in this unit's pool,
  // one entry per signature, so a type published once is taken once however
  // many connections name it.
  std::unordered_map<const hir::UnitSignature*, hir::TypeImportMemo>
      signature_type_memos_;
  // Where each instance bound to an interface port a name passed stands among
  // the instances bound there, by the instance's body, so naming every one of
  // them costs one lookup each.
  std::unordered_map<
      const slang::ast::Symbol*,
      std::unordered_map<const slang::ast::Scope*, BoundInstance>>
      bound_instances_;
  // The variables of this unit a `ref` port gives a name to.
  std::unordered_set<const slang::ast::Symbol*> ref_port_variables_;
  // The variables of this unit one continuous assignment gives the whole of
  // their value.
  std::unordered_set<const slang::ast::Symbol*> driven_variables_;
  // The records of the structural scopes declared or lowered now: the one a
  // walk is in last, each scope enclosing it before it.
  std::deque<DeclaredScope> declared_scopes_;
  // Each class those scopes are published as, in this unit's own types, once
  // per class whatever the number of scopes of it, which the signature states
  // in its own and the walk lowering each scope of it hands on.
  std::map<support::DefPath, hir::ScopeClassSignature> scope_classes_;

  std::unordered_map<const slang::ast::Type*, hir::TypeId> type_cache_;
  std::unordered_map<const slang::ast::ClassType*, ClassMethods> class_methods_;
  std::unordered_map<const slang::ast::CovergroupBodySymbol*, CoverageItems>
      coverage_items_;
  // Whether the unit names the coverage library, and each class counting one
  // of its coverpoints, in the order they were named.
  bool names_coverage_library_ = false;
  std::vector<std::pair<const slang::ast::ClassType*, hir::ClassId>>
      coverpoint_classes_;
  std::unordered_set<const slang::ast::ClassType*> coverpoint_classes_named_;
  // The identity of every class this unit's lowering has resolved, so the walk
  // up slang's parent chain finding the unit declaring a class runs once per
  // class.
  std::unordered_map<const slang::ast::ClassType*, hir::ClassId> class_cache_;
  // The classes of other units whose declarations this unit reads once every
  // body has lowered.
  std::vector<hir::ClassId> pending_declaration_reads_;
  // The same for each covergroup this unit's lowering has resolved.
  std::unordered_map<const slang::ast::CovergroupType*, hir::CovergroupId>
      covergroup_cache_;
  // A covergroup whose identity is minted and whose declaration is not. Its
  // expressions name what encloses it, so it waits on what it lowers with: the
  // class embedding it where a namespace holds that class, and otherwise the
  // scope replicating it.
  struct PendingCovergroup {
    const slang::ast::CovergroupType* covergroup = nullptr;
    hir::CovergroupId id;
    source::Span span;
  };
  std::unordered_map<const slang::ast::Scope*, std::vector<PendingCovergroup>>
      pending_covergroups_;
  // Those lowered with the class embedding each, until the namespace holding
  // the classes takes them.
  hir::ReplicatedCovergroups embedded_covergroups_;
  std::unordered_map<const slang::ast::Scope*, std::vector<PendingClassBody>>
      pending_class_bodies_;
  ForeignImportBindings foreign_import_bindings_;
  std::unordered_map<const slang::ast::PatternVarSymbol*, hir::PatternId>
      pattern_var_bindings_;
  // The classes some lowered scope holds the code of.
  std::set<hir::ClassId> classes_with_code_;
  std::map<ScopeFrameId, hir::ScopeRoutes> routes_by_frame_;
  std::map<ScopeFrameId, LoopBlockSelects> loop_selects_by_frame_;
  std::map<ScopeFrameId, NamedClockingEvents> clocking_events_by_frame_;
  std::map<ScopeFrameId, ScopeUnderConstruction> scopes_under_construction_;
  std::uint32_t next_scope_frame_ = 0;
  // The procedural scopes each class of this unit minted, which outlive any
  // one structural scope's record since a class's code is lowered where the
  // scope replicating it is.
  std::unordered_map<const slang::ast::Symbol*, MintedProceduralScope>
      class_procedural_scopes_;
};

template <typename Visit>
auto UnitLowerer::WalkOwnDeclarations(Visit& visit)
    -> std::invoke_result_t<Visit&, const slang::ast::Symbol&> {
  using Result = std::invoke_result_t<Visit&, const slang::ast::Symbol&>;
  const auto owned = [&](const slang::ast::Symbol& member) -> Result {
    if (Owns(member)) return visit(member);
    return Result();
  };
  const auto name_of = [&](const slang::ast::ClassType& cls) {
    return UnitName(cls, Names());
  };
  const auto enters = [&](const slang::ast::ClassType& spec) {
    return Owns(spec);
  };
  // The walk starts at the unit's home, which the unit holds by its being its
  // home, so the home is visited before what is inside it without the test
  // each declaration inside it takes.
  if constexpr (std::is_void_v<Result>) {
    visit(home_->asSymbol());
  } else {
    if (auto r = visit(home_->asSymbol()); !r) return r;
  }
  for (const slang::ast::ClassType* cls :
       LibraryClassesHeldBy(home_->asSymbol())) {
    if constexpr (std::is_void_v<Result>) {
      WalkDeclarationScopes(*cls, visit, name_of, enters);
    } else {
      if (auto r = WalkDeclarationScopes(*cls, visit, name_of, enters); !r) {
        return r;
      }
    }
  }
  return WalkDeclarationScopes(*home_, owned, name_of, enters);
}

// Mints the identity of every procedural scope the bodies of `walked`
// declare, into the registry of the declaration scope that owns them -- a
// structural scope or a class. A procedural scope is what slang records as
// one: a process body, a subroutine body, and each block that introduces
// declarations or carries a name (LRM 9.3.4 / 9.3.5); a construct that
// introduces neither is transparent and is no scope at all, so nothing is
// minted for it. Instance and generate members are not crossed, being their
// own declaration scopes with their own registries.
//
// Identity precedes bodies because a `disable` names a block or task by static
// declaration identity (LRM 9.6.2) and so can name one whose body lowers later
// or lives in another body entirely. Only what a name can reach from elsewhere,
// and a block a static is written in, is minted here, so nothing is minted
// that no body goes on to fill -- a block instance its body was not lowered
// from mints the identities the one it was lowered from fills, since the
// source orders both alike. The walk that lowers a body mints and fills every
// other scope it opens, and the lexical nesting -- which slang's member list
// does not follow -- is recorded there, where it is known.
// `declaring` is the scope whose registry the minted identities index, and
// `walked` the scope being scanned for them; the two part company as the walk
// descends into blocks the declaration scope still owns.
void DeclareProceduralScopes(
    const slang::ast::Scope& declaring, const slang::ast::Scope& walked,
    UnitLowerer& owner,
    base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>& scopes);

}  // namespace lyra::lowering::ast_to_hir

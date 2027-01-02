#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <iterator>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/types/Type.h>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/clocking_event_id.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/instance_position.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_clocking.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_scope_ref.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/resolved_method.hpp"
#include "lyra/hir/resolved_value_id.hpp"
#include "lyra/hir/run_time_class_reference.hpp"
#include "lyra/hir/scope_class.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/stated_run_time_class.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_import.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/hir/unit_signature.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/ast_to_hir/canonical_body.hpp"
#include "lyra/lowering/ast_to_hir/climb.hpp"
#include "lyra/lowering/ast_to_hir/connected_interface.hpp"
#include "lyra/lowering/ast_to_hir/constant_value.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_access.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_decl.hpp"
#include "lyra/lowering/ast_to_hir/expression/references.hpp"
#include "lyra/lowering/ast_to_hir/expression/view_names.hpp"
#include "lyra/lowering/ast_to_hir/generate_construct.hpp"
#include "lyra/lowering/ast_to_hir/inferred_clocking.hpp"
#include "lyra/lowering/ast_to_hir/instance_array_shape.hpp"
#include "lyra/lowering/ast_to_hir/part_positions.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/sensitivity.hpp"
#include "lyra/lowering/ast_to_hir/std_classes.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::lowering::ast_to_hir {

auto StepsOf(
    std::span<const slang::ast::HierarchicalReference::Element> path,
    std::size_t expansions_around) -> std::vector<WrittenStep> {
  std::vector<WrittenStep> steps;
  steps.reserve(path.size());
  for (const slang::ast::HierarchicalReference::Element& element : path) {
    steps.push_back(
        WrittenStep{
            .element = element, .expansions_around = expansions_around});
  }
  return steps;
}

namespace {

// Whether a path the source wrote passes a block of a generate construct.
auto PassesAGenerateBlock(std::span<const WrittenStep> written) -> bool {
  return std::ranges::any_of(written, [](const WrittenStep& step) {
    return step.element.symbol->kind == slang::ast::SymbolKind::GenerateBlock;
  });
}

// The interface port `step` names, or nothing where it names anything else.
auto PortAt(const WrittenStep& step) -> const slang::ast::InterfacePortSymbol* {
  return step.element.symbol->as_if<slang::ast::InterfacePortSymbol>();
}

// Whether a path the source wrote passes an interface port.
auto PassesAnInterfacePort(std::span<const WrittenStep> written) -> bool {
  return std::ranges::any_of(
      written, [](const WrittenStep& step) { return PortAt(step) != nullptr; });
}

// The hop a name takes into `symbol` where this unit declares nothing about
// it, as the front end resolved the name: a generate block or a procedural
// scope. Nothing for anything else a path can pass, which no route yet walks.
auto NamedHopInto(
    const slang::ast::Symbol& symbol, const LoopSelectOf& select_of)
    -> std::optional<NamedHop> {
  const std::string name{symbol.name};
  if (const auto* block = symbol.as_if<slang::ast::GenerateBlockSymbol>()) {
    // A loop's block is named by its construct, and a select picks it out
    // (LRM 27.4).
    if (block->getArrayIndex() != nullptr) {
      return LoopBlockHop{.block = block, .position = select_of(*block)};
    }
    return ChosenBlockHop{.block = block};
  }
  if (symbol.kind == slang::ast::SymbolKind::Subroutine ||
      symbol.kind == slang::ast::SymbolKind::StatementBlock) {
    return ProceduralHop{.step = ProceduralStepOf(symbol)};
  }
  // A clocking block is no object either: what it declares is storage of the
  // instance holding it (LRM 14.7).
  if (symbol.kind == slang::ast::SymbolKind::ClockingBlock) {
    return ProceduralHop{.step = support::ClockingBlockStep{.name = name}};
  }
  return std::nullopt;
}

// How a name reaches `scope` from the scope standing above it where this unit
// declares nothing about it, and that scope. An instance is reached from where
// it was declared, together with the element of an array it is (LRM 23.3.2); a
// loop's block from above its construct, which is no scope a route steps
// through on its own (LRM 27.4).
struct NamedHopUp {
  std::optional<NamedHop> hop;
  const slang::ast::Scope* scope = nullptr;
};

auto NamedHopAbove(
    const slang::ast::Scope& scope, const LoopSelectOf& select_of)
    -> NamedHopUp {
  const slang::ast::Symbol& symbol = scope.asSymbol();
  if (const auto* body = symbol.as_if<slang::ast::InstanceBodySymbol>()) {
    const slang::ast::InstanceSymbol* inst = body->parentInstance;
    if (inst == nullptr) return NamedHopUp{};
    const slang::ast::Symbol& declared = OwnerOfInstance(*inst);
    return NamedHopUp{
        .hop =
            InstanceHop{
                .onto = body,
                .name = std::string{declared.name},
                .indices = {inst->arrayPath.begin(), inst->arrayPath.end()}},
        .scope = declared.getHierarchicalParent()};
  }
  const slang::ast::Scope* above = symbol.getHierarchicalParent();
  if (const auto* block = symbol.as_if<slang::ast::GenerateBlockSymbol>();
      block != nullptr && block->getArrayIndex() != nullptr) {
    above = above->asSymbol().getHierarchicalParent();
  }
  return NamedHopUp{.hop = NamedHopInto(symbol, select_of), .scope = above};
}

// The hops a name takes from `from` down to `to`, which stands in it, each
// resolved against what the scope above it published. Nothing where `to` does
// not stand in `from`, or the way down passes a scope no route walks.
auto NamedHopsDown(
    const slang::ast::Scope& from, const slang::ast::Scope& to,
    const LoopSelectOf& select_of) -> std::optional<std::vector<NamedHop>> {
  std::vector<NamedHop> hops;
  for (const slang::ast::Scope* scope = &to; scope != &from;) {
    if (scope == nullptr) return std::nullopt;
    auto above = NamedHopAbove(*scope, select_of);
    if (!above.hop.has_value()) return std::nullopt;
    hops.emplace_back(*std::move(above.hop));
    scope = above.scope;
  }
  std::ranges::reverse(hops);
  return hops;
}

}  // namespace

auto NotReachedFromHere(source::SpanId span, std::string_view name)
    -> std::unexpected<diag::Diagnostic> {
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedExpressionForm,
      "reaching '{}' from here is not yet supported", name);
}

auto InstanceOfTypeNotReached(
    source::SpanId span, const slang::ast::Scope& scope)
    -> std::unexpected<diag::Diagnostic> {
  if (VirtualInterfaceInstanceOf(InstanceHolding(scope)) != nullptr) {
    return diag::Fail(
        span, diag::DiagCode::kUnsupportedClassFeature,
        "a class that depends on a type reached through a virtual interface "
        "is not yet supported");
  }
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedClassFeature,
      "reaching, from here, the instance that holds a type another instance "
      "declares is not yet supported");
}

auto UnitLowerer::PublishedLoopOf(
    const slang::ast::GenerateBlockArraySymbol& loop)
    -> std::pair<hir::ScopeClassId, hir::PublishedLoopId> {
  const hir::ScopeClassId holder = PublishedClassOf(*loop.getParentScope());
  const auto& loops = unit_.scope_classes.Signature(holder).loops;
  if (const auto at = loops.IdOf(std::string{loop.name})) return {holder, *at};
  throw InternalError(
      "UnitLowerer::PublishedLoopOf: a scope holding a named loop generate "
      "construct publishes it");
}

auto UnitLowerer::RoutesOf(ScopeFrameId owner_frame) -> hir::ScopeRoutes& {
  return routes_by_frame_[owner_frame];
}

auto UnitLowerer::NumberClockingEvent(
    ScopeFrameId owner_frame, const ClockingEvent& event)
    -> hir::ClockingEventId {
  NamedClockingEvents& named = clocking_events_by_frame_[owner_frame];
  const std::size_t hash = HashOfClock(event);
  const auto [first, last] = named.by_hash.equal_range(hash);
  for (const auto& [of_event, id] : std::ranges::subrange(first, last)) {
    if (IsSameClock(named.events.Get(id), event)) return id;
  }
  const hir::ClockingEventId added = named.events.Add(event);
  named.by_hash.emplace(hash, added);
  return added;
}

auto UnitLowerer::ClockingEventNumbered(
    ScopeFrameId owner_frame, hir::ClockingEventId id) const
    -> const ClockingEvent& {
  const auto it = clocking_events_by_frame_.find(owner_frame);
  if (it == clocking_events_by_frame_.end()) {
    throw InternalError(
        "UnitLowerer::ClockingEventNumbered: the scope names no clocking "
        "event");
  }
  return it->second.events.Get(id);
}

auto UnitLowerer::TakeRoutesForFrame(ScopeFrameId owner_frame)
    -> hir::ScopeRoutes {
  scopes_under_construction_.erase(owner_frame);
  clocking_events_by_frame_.erase(owner_frame);
  loop_selects_by_frame_.erase(owner_frame);
  const auto it = routes_by_frame_.find(owner_frame);
  if (it == routes_by_frame_.end()) {
    return {};
  }
  auto out = std::move(it->second);
  routes_by_frame_.erase(it);
  return out;
}

void UnitLowerer::BeginScope(
    ScopeFrameId frame, StructuralScopeLowerer& lowerer,
    hir::StructuralScope& scope) {
  scopes_under_construction_.insert_or_assign(
      frame, ScopeUnderConstruction{.lowerer = &lowerer, .scope = &scope});
}

auto UnitLowerer::RouteHolderOf(const WalkFrame& frame) const
    -> const ScopeUnderConstruction& {
  const auto it = scopes_under_construction_.find(frame.Current());
  if (it == scopes_under_construction_.end()) {
    throw InternalError(
        "UnitLowerer::RouteHolderOf: a name is read where no scope holding "
        "its routes is being built");
  }
  return it->second;
}

auto UnitLowerer::LoopSelect(
    const WalkFrame& frame, const slang::ast::Expression& select)
    -> diag::Result<hir::ExprId> {
  LoopBlockSelects& selects = loop_selects_by_frame_[frame.Current()];
  const std::size_t hash = HashOfExpression(select);
  const auto [first, last] = selects.written.equal_range(hash);
  for (const auto& [of_select, known] : std::ranges::subrange(first, last)) {
    if (IsSameExpression(
            known.select, known.within, &select, frame.expansion_stack)) {
      return known.lowered;
    }
  }
  const ScopeUnderConstruction& holder = RouteHolderOf(frame);
  WalkFrame in_holder = frame;
  in_holder.current_code = &holder.scope->code;
  auto expr = holder.lowerer->LowerExpr(select, in_holder);
  if (!expr) return std::unexpected(std::move(expr.error()));
  const hir::ExprId lowered = in_holder.Exprs().Add(*std::move(expr));
  selects.written.emplace(
      hash,
      LoopBlockSelects::Written{
          .select = &select,
          .within =
              {frame.expansion_stack.begin(), frame.expansion_stack.end()},
          .lowered = lowered});
  return lowered;
}

auto UnitLowerer::LoopSelects(
    const WalkFrame& frame, std::span<const WrittenStep> written)
    -> diag::Result<LoopSelectOf> {
  // Each loop's block a route passes is the one its select picks in the
  // object the route is walked from, so the select goes where the route is
  // held, beside it, lowered by the scope holding it as it is read from
  // `frame`, outside every sequence and property entered after the name was
  // written.
  std::vector<std::pair<const slang::ast::Symbol*, hir::ExprId>> lowered;
  for (const auto& [element, expansions_around] : written) {
    const slang::ast::Expression* select = LoopBlockSelectOf(element);
    if (select == nullptr) continue;
    WalkFrame at_name = frame;
    at_name.expansion_stack.erase(
        std::next(
            at_name.expansion_stack.begin(),
            static_cast<std::ptrdiff_t>(expansions_around)),
        at_name.expansion_stack.end());
    auto stated = LoopSelect(at_name, *select);
    if (!stated) return std::unexpected(std::move(stated.error()));
    lowered.emplace_back(element.symbol, *stated);
  }
  return LoopSelectOf{
      [lowered = std::move(lowered),
       indices = &loop_selects_by_frame_[frame.Current()].indices,
       exprs = &RouteHolderOf(frame).scope->code.exprs,
       int_type = unit_.builtins.int_type](
          const slang::ast::GenerateBlockSymbol& block) -> hir::ExprId {
        for (const auto& [picked, position] : lowered) {
          if (picked == &block) return position;
        }
        const std::int64_t index = LoopIndexOf(block);
        if (const auto known = indices->find(index); known != indices->end()) {
          return known->second;
        }
        // No source text writes this select, so it has no span.
        const hir::ExprId stated =
            exprs->Add(hir::MakeIntLiteral(index, int_type, source::SpanId{}));
        indices->emplace(index, stated);
        return stated;
      }};
}

auto UnitLowerer::MakeRoutedMemberRef(
    ScopeFrameId owner_frame, hir::ValueRoute route, source::SpanId span)
    -> hir::Expr {
  const hir::TypeId type = hir::CellOf(route.leaf).type;
  return hir::MakeRefExpr(
      RoutedMemberCell(owner_frame, std::move(route)), type, span);
}

auto UnitLowerer::RoutedMemberCell(
    ScopeFrameId owner_frame, hir::ValueRoute route) -> hir::RoutedValueRef {
  return hir::RoutedValueRef{
      .id = RoutesOf(owner_frame).values.Intern(std::move(route))};
}

auto UnitLowerer::PublishedMemberLeafOf(
    hir::ScopeClassId scope_class, hir::PublishedMemberId member) const
    -> hir::PublishedMemberLeaf {
  // The member's type is already in this unit's pool, because the record
  // brought it there.
  const hir::PublishedMember& published =
      unit_.scope_classes.Signature(scope_class).members.Get(member);
  return hir::PublishedMemberLeaf{
      .scope_class = scope_class,
      .member = member,
      .storage = published.storage,
      .type = published.type};
}

auto UnitLowerer::ResolveRouteTarget(
    const slang::ast::ValueSymbol& value, const ScopeRoute& route,
    source::Span span) -> diag::Result<hir::DataLeaf> {
  const auto unsupported = [&] {
    return NotReachedFromHere(InternSpan(span), value.name);
  };

  return std::visit(
      Overloaded{
          // A route that landed on a scope of another unit names what that
          // scope published, as held by the scope the named blocks and
          // subroutines the name went on through lead to, and the signature
          // also states what storage it is -- so nothing about it is read off
          // the unit that declared it. Every declaration a name may reach is
          // published (LRM 23.6), so one that is not is a form this compiler
          // does not publish yet.
          [&](const InPublishedScope& on) -> diag::Result<hir::DataLeaf> {
            const hir::ScopeClassSignature& published =
                unit_.scope_classes.Signature(on.scope_class);
            const auto member = published.FindMember(
                value.name, support::Extended(published.class_path, on.within));
            if (!member.has_value()) return unsupported();
            return PublishedMemberLeafOf(on.scope_class, *member);
          },
          // A route that stays in this unit's layout names this unit's own
          // declaration. For a static a name reaches through a procedural
          // scope (LRM 23.9 puts a block, a task and a function on that path
          // alike), the declaration is the scope's own data object, so every
          // such scope between describes where the source wrote it rather
          // than a step the route takes.
          [&](const InOwnScope&) -> diag::Result<hir::DataLeaf> {
            auto type = InternType(
                value.getType(), frontend::PointSpanOf(value.location));
            if (!type) return std::unexpected(std::move(type.error()));
            if (const auto data_object =
                    LookupStructuralDataObjectBinding(value)) {
              auto storage = DeclarationStorage(value);
              if (!storage) return std::unexpected(std::move(storage.error()));
              return hir::StructuralDataObjectLeaf{
                  .object = data_object->var_id,
                  .storage = *std::move(storage),
                  .type = *type};
            }
            return unsupported();
          }},
      route.place);
}

auto UnitLowerer::MakeRoutedValueRef(
    const slang::ast::ValueSymbol& value, ScopeFrameId owner_frame,
    ScopeRoute route, source::Span span) -> diag::Result<hir::RoutedValueRef> {
  auto leaf = ResolveRouteTarget(value, route, span);
  if (!leaf) return std::unexpected(std::move(leaf.error()));
  const hir::RoutedValueRefId id = RoutesOf(owner_frame)
                                       .values.Intern(
                                           hir::ValueRoute{
                                               .base = std::move(route.base),
                                               .steps = std::move(route.steps),
                                               .leaf = *std::move(leaf)});
  return hir::RoutedValueRef{.id = id};
}

auto UnitLowerer::MakeRoutedObjectRef(
    ScopeFrameId owner_frame, ScopeRoute route, hir::TypeId object_type)
    -> hir::RoutedObjectRef {
  const hir::RoutedObjectRefId id =
      RoutesOf(owner_frame)
          .objects.Intern(
              hir::ObjectRoute{
                  .base = std::move(route.base),
                  .steps = std::move(route.steps),
                  .leaf = hir::ScopeLeaf{.type = object_type}});
  return hir::RoutedObjectRef{.id = id};
}

auto UnitLowerer::MakeRoutedViewPlaceRef(
    ScopeFrameId owner_frame, const ScopeRoute& route,
    hir::ScopeClassId scope_class, hir::PublishedViewNameId name,
    const hir::ViewDefinedPlace& place) -> hir::RoutedViewPlaceRef {
  std::vector<hir::RoutedValueRef> parts;
  parts.reserve(place.parts.size());
  for (const hir::MemberProjection& part : place.parts) {
    parts.push_back(RoutedMemberCell(
        owner_frame,
        hir::ValueRoute{
            .base = route.base,
            .steps = route.steps,
            .leaf = PublishedMemberLeafOf(scope_class, part.member)}));
  }
  return hir::RoutedViewPlaceRef{
      .id = RoutesOf(owner_frame)
                .view_places.Intern(
                    hir::ViewPlaceRoute{
                        .scope_class = scope_class,
                        .name = name,
                        .parts = std::move(parts)})};
}

namespace {

// The steps of `inst.port.task` past the instance.
constexpr std::size_t kPortAndTask = 2;

// The interface port a `disable` of a task the interface leaves to its modules
// names the task through, where it reaches the task through a module instance,
// `inst.port.task`. Any other name of the task names the interface's.
auto PortNamedThroughAnInstance(
    const slang::ast::Symbol& target,
    const slang::ast::HierarchicalReference& reference)
    -> const slang::ast::InterfacePortSymbol* {
  const auto* task = target.as_if<slang::ast::SubroutineSymbol>();
  if (task == nullptr ||
      !task->flags.has(slang::ast::MethodFlags::InterfaceExtern) ||
      reference.path.size() <= kPortAndTask) {
    return nullptr;
  }
  const std::span written = reference.path.last(kPortAndTask + 1);
  const slang::ast::Symbol& instance = *written[0].symbol;
  const slang::ast::Symbol& port = *written[1].symbol;
  const slang::ast::Symbol& named = *written[2].symbol;
  if (&named != &target || instance.kind != slang::ast::SymbolKind::Instance) {
    return nullptr;
  }
  return port.as_if<slang::ast::InterfacePortSymbol>();
}

// What the module holding `port` defines of the task `prototype` declares.
auto DefinitionThrough(
    const slang::ast::MethodPrototypeSymbol& prototype,
    const slang::ast::InterfacePortSymbol& port)
    -> const slang::ast::SubroutineSymbol* {
  for (const auto* defined = prototype.getFirstExternImpl(); defined != nullptr;
       defined = defined->getNextImpl()) {
    if (defined->qualifier == &port) return defined->impl;
  }
  return nullptr;
}

// Whether `scope` is a scope of a class or a namespace, so that nothing on
// the object tree holds it.
auto IsOutsideEveryInstance(const slang::ast::Scope& scope) -> bool {
  for (const slang::ast::Scope* around = scope.asSymbol().getParentScope();
       around != nullptr; around = around->asSymbol().getParentScope()) {
    const slang::ast::Symbol& holder = around->asSymbol();
    if (holder.kind == slang::ast::SymbolKind::InstanceBody) return false;
    if (holder.kind == slang::ast::SymbolKind::ClassType ||
        holder.kind == slang::ast::SymbolKind::Package ||
        holder.kind == slang::ast::SymbolKind::CompilationUnit) {
      return true;
    }
  }
  return false;
}

}  // namespace

auto UnitLowerer::DisableTargetOf(
    const WalkFrame& frame, const slang::ast::Symbol& target,
    const slang::ast::HierarchicalReference& reference, source::Span span)
    -> diag::Result<std::optional<hir::DisableTarget>> {
  // The name starts where it was written to, whatever it turns out to end at.
  RouteOrigin origin = StartOf(frame, target, reference);
  const slang::ast::InterfacePortSymbol* port =
      PortNamedThroughAnInstance(target, reference);
  if (port == nullptr) return DisableTargetFrom(frame, target, origin, span);

  // Named through a module instance it is that module's definition alone, and
  // of a task every connected module may define, a module defining none has no
  // call to end (LRM 25.7.4).
  const slang::ast::MethodPrototypeSymbol& prototype =
      *target.as<slang::ast::SubroutineSymbol>().getPrototype();
  const slang::ast::SubroutineSymbol* definition =
      DefinitionThrough(prototype, *port);
  if (definition != nullptr) {
    std::vector<slang::ast::HierarchicalReference::Element> path(
        reference.path.begin(), reference.path.end() - kPortAndTask);
    path.emplace_back(*definition);
    origin.written = StepsOf(path, frame.expansion_stack.size());
    return DisableTargetFrom(frame, *definition, origin, span);
  }
  if (prototype.flags.has(slang::ast::MethodFlags::ForkJoin)) {
    return std::nullopt;
  }
  return DisableTargetFrom(frame, target, origin, span);
}

auto UnitLowerer::DisableTargetFrom(
    const WalkFrame& frame, const slang::ast::Symbol& target,
    const RouteOrigin& origin, source::Span span)
    -> diag::Result<hir::DisableTarget> {
  // A name leaving the instance, or passing a generate block or an interface
  // port, reaches a target only its publication says anything about, whatever
  // this unit minted for the scope it resolved to here.
  const auto minted = NamesOwnDeclaration(origin)
                          ? LookupMintedProceduralScope(target)
                          : std::nullopt;
  // A scope's identity indexes its declaring scope's registry, so one the
  // body's own declaration scope declares is named outright.
  if (minted.has_value() && minted->owner == &frame.ProceduralScopeOwner()) {
    return hir::DisableTarget{hir::DirectDisableTarget{.scope = minted->scope}};
  }
  // Any other is reached by a route. One the reader's own structural scope
  // minted is named by that identity over the route that climbs nothing, the
  // procedural scopes around it being where it sits rather than steps of their
  // own. One a scope enclosing the reader minted, or one of another unit, is
  // reached through what the scope declaring it published, so the route runs
  // down to the target itself, and that path is what it was published by.
  const std::optional<ScopeFrameId> minted_frame =
      minted.has_value() ? FindScopeFrame(*minted->owner) : std::nullopt;
  const bool minted_in_own_scope = [&] {
    if (!minted_frame.has_value()) return false;
    const auto hops = frame.HopsTo(*minted_frame);
    return hops.has_value() && hops->value == 0;
  }();
  std::optional<ScopeRoute> route;
  std::optional<hir::DisableLeaf> leaf;
  if (minted_in_own_scope) {
    route = ScopeRoute::Enclosing(hir::StructuralHops{0});
    leaf = hir::DisableTargetLeaf{.scope = minted->scope};
  } else {
    const auto* scope = target.as_if<slang::ast::Scope>();
    if (scope == nullptr) {
      throw InternalError(
          "UnitLowerer::DisableTargetOf: a disable names a block or a task, "
          "each of which defines a scope");
    }
    if (IsOutsideEveryInstance(*scope)) {
      return diag::Fail(
          frame.InternSpan(span), diag::DiagCode::kUnsupportedStatementForm,
          "naming '{}', which a package, a class or a compilation unit "
          "declares, as a scope is not yet supported",
          target.name);
    }
    auto walked =
        RouteToScopeOrRefuse(frame, *scope, origin, target.name, span);
    if (!walked) return std::unexpected(std::move(walked.error()));
    route = *std::move(walked);
    if (const auto* on = std::get_if<InPublishedScope>(&route->place)) {
      const hir::ScopeClassSignature& signature =
          unit_.scope_classes.Signature(on->scope_class);
      const std::optional<hir::PublishedDisableTargetId> published =
          signature.disable_targets.IdOf(
              support::Extended(signature.class_path, on->within));
      if (published.has_value()) {
        leaf = hir::PublishedDisableTargetLeaf{
            .scope_class = on->scope_class, .target = *published};
      }
    }
  }
  if (!leaf.has_value()) {
    return NotReachedFromHere(frame.InternSpan(span), target.name);
  }
  const hir::RoutedDisableTargetRefId id =
      RoutesOf(frame.Current())
          .disable_targets.Intern(
              hir::DisableTargetRoute{
                  .base = std::move(route->base),
                  .steps = std::move(route->steps),
                  .leaf = *std::move(leaf)});
  return hir::DisableTarget{hir::RoutedDisableTarget{
      .target = hir::RoutedDisableTargetRef{.id = id}}};
}

auto UnitLowerer::StandsInAnotherInstance(const slang::ast::Scope& scope) const
    -> bool {
  const slang::ast::Scope* holding = scope.getContainingInstance();
  return holding != nullptr && holding != scope_;
}

namespace {

// The scope a path step stands for or is declared in: an instance's body for
// an instance, and the scope declaring anything else. Nothing for `$root` or an
// array of instances, which stand for no one scope.
auto ScopeOfStep(const slang::ast::Symbol& step) -> const slang::ast::Scope* {
  if (const auto* inst = step.as_if<slang::ast::InstanceSymbol>()) {
    return &inst->body;
  }
  if (step.kind == slang::ast::SymbolKind::Root ||
      step.kind == slang::ast::SymbolKind::InstanceArray) {
    return nullptr;
  }
  return step.getParentScope();
}

}  // namespace

auto NamesOwnDeclaration(const RouteOrigin& origin) -> bool {
  return std::holds_alternative<FromReader>(origin.start) &&
         !PassesAGenerateBlock(origin.written) &&
         !PassesAnInterfacePort(origin.written);
}

auto HandedScopeName(std::size_t position) -> std::string {
  return std::format("handed scope {}", position);
}

auto UnitLowerer::StartOf(
    const WalkFrame& frame, const slang::ast::Symbol& found,
    const slang::ast::HierarchicalReference& written) -> RouteOrigin {
  return StartWithin(frame, frame.expansion_stack, found, written);
}

auto UnitLowerer::StartWithin(
    const WalkFrame& frame, std::span<const ExpansionInstance> around,
    const slang::ast::Symbol& found,
    const slang::ast::HierarchicalReference& written) -> RouteOrigin {
  std::vector<WrittenStep> steps = StepsOf(written.path, around.size());
  if (!hir::RootsAnObject(unit_.definition)) {
    return RouteOrigin{.start = FromReader{}, .written = std::move(steps)};
  }

  // A name the body of a sequence or property writes binds in the scope
  // declaring it or in one around that (LRM 16.8, 11.12), so where the
  // instance reached that declaration by a hierarchical name, the name goes on
  // from where that one led, through the blocks it selected on the way there. A
  // block entered below the scope the name binds in is none of them.
  const slang::ast::Symbol& head = *HeadOfName(found, written);
  if (const ExpansionInstance* expansion = ExpansionWriting(around, head)) {
    RouteOrigin origin = StartWithin(
        frame, ExpansionsAround(around, *expansion),
        expansion->instance->symbol, *ReachedThrough(*expansion->instance));
    const slang::ast::Scope& binds_in = *ScopeBeside(head);
    std::erase_if(origin.written, [&](const WrittenStep& step) {
      const auto* block =
          step.element.symbol->as_if<slang::ast::GenerateBlockSymbol>();
      return block != nullptr && !EnclosesInOneInstance(*block, binds_in);
    });
    std::ranges::move(steps, std::back_inserter(origin.written));
    return origin;
  }

  // Upward the name stands in the scope it landed in, an instance or a
  // generate block the reader stands in or a top-level instance; the route
  // starts at a scope of that scope's class, as far out among those as the
  // search went, and the walk down is the one the name writes. A name that
  // never leaves the instance starts at the reader, and so does one that starts
  // at a port of the reader's own instance, which declares it (LRM 25.3).
  // One whose declaration and the head of its path stand in no other instance
  // never leaves it, and any other is looked up in the environment.
  const slang::ast::Scope* found_in = ScopeOfStep(found);
  const slang::ast::Scope* head_in = ScopeOfStep(head);
  if (found_in != nullptr && head_in != nullptr &&
      !StandsInAnotherInstance(*found_in) &&
      !StandsInAnotherInstance(*head_in)) {
    return RouteOrigin{.start = FromReader{}, .written = std::move(steps)};
  }
  const slang::ast::Scope* landed = environment_.LandingOf(found, written);
  if (landed == nullptr) {
    return RouteOrigin{.start = FromReader{}, .written = std::move(steps)};
  }
  return RouteOrigin{
      .start = StartInEnclosing(*landed), .written = std::move(steps)};
}

auto UnitLowerer::StartsOfNames(
    const WalkFrame& frame,
    std::span<const slang::ast::Expression* const> names)
    -> std::vector<RouteOrigin> {
  std::vector<RouteOrigin> origins;
  bool from_reader = names.empty();
  for (const slang::ast::Expression* name : names) {
    RouteOrigin origin{.start = FromReader{}, .written = {}};
    if (const auto* hierarchical =
            name->as_if<slang::ast::HierarchicalValueExpression>()) {
      origin = StartOf(frame, hierarchical->symbol, hierarchical->ref);
    } else if (
        const auto* plain = name->as_if<slang::ast::NamedValueExpression>()) {
      origin = StartOf(frame, plain->symbol, {});
    }
    if (NamesOwnDeclaration(origin)) {
      from_reader = true;
    } else {
      origins.push_back(std::move(origin));
    }
  }
  if (from_reader) {
    origins.push_back(RouteOrigin{.start = FromReader{}, .written = {}});
  }
  return origins;
}

auto UnitLowerer::TranslateReferenceRoute(
    const WalkFrame& frame, const slang::ast::ValueSymbol& value,
    RouteOrigin origin, source::Span span)
    -> diag::Result<hir::RoutedValueRef> {
  // Where the target's storage is the reader's own scope's (LRM 23.9), the
  // route climbs nothing and the leaf names the declaration. One a scope
  // enclosing the reader declares is reached through what that scope
  // published, and a name that left the reader's instance, or that passes a
  // generate block or an interface port, is walked to whatever it reaches in
  // each object.
  if (NamesOwnDeclaration(origin)) {
    const auto data_object = LookupStructuralDataObjectBinding(value);
    const std::optional<hir::StructuralHops> hops =
        data_object ? frame.HopsTo(data_object->home_frame) : std::nullopt;
    if (hops.has_value() && hops->value == 0) {
      return MakeRoutedValueRef(
          value, frame.Current(), ScopeRoute::Enclosing(hir::StructuralHops{0}),
          span);
    }
  }
  const slang::ast::Scope* owner = value.getHierarchicalParent();
  if (owner == nullptr) {
    throw InternalError(
        "UnitLowerer::TranslateReferenceRoute: a value a name reaches is "
        "declared by a scope -- please report this as a bug");
  }
  auto route =
      RouteToScopeOrRefuse(frame, *owner, std::move(origin), value.name, span);
  if (!route) return std::unexpected(std::move(route.error()));
  return MakeRoutedValueRef(value, frame.Current(), *std::move(route), span);
}

auto UnitLowerer::BoundInstanceHolding(
    const slang::ast::InterfacePortSymbol& port, const slang::ast::Scope& scope)
    -> std::optional<BoundInstance> {
  auto [known, first] = bound_instances_.try_emplace(&port);
  if (first) {
    const auto declared = port.getDeclaredRange();
    if (!declared.has_value()) {
      throw InternalError(
          "UnitLowerer::BoundInstanceHolding: the front end refuses an "
          "interface port whose range is not constant");
    }
    // What this unit's own port is bound to is what the parent of the instance
    // being lowered wrote; any other port is one of the instance the front end
    // resolved the name through.
    const ConnectedInterface connected =
        port.getParentScope() == scope_
            ? environment_.BindingOf(port)
            : ConnectedInterfaceOf(port.getConnection());
    // The instances are listed row-major over the port's ranges, so where one
    // stands is one select per dimension, the last varying fastest.
    for (std::size_t at = 0; at < connected.instances.size(); ++at) {
      std::vector<std::uint32_t> selects(declared->size());
      std::size_t position = at;
      for (std::size_t dim = selects.size(); dim-- > 0;) {
        const auto width = static_cast<std::size_t>((*declared)[dim].width());
        selects[dim] = static_cast<std::uint32_t>(position % width);
        position /= width;
      }
      const slang::ast::InstanceSymbol* instance = connected.instances[at];
      known->second.emplace(
          &instance->body,
          BoundInstance{.instance = instance, .selects = std::move(selects)});
    }
  }
  for (const slang::ast::Scope* around = &scope; around != nullptr;
       around = around->asSymbol().getHierarchicalParent()) {
    if (const auto bound = known->second.find(around);
        bound != known->second.end()) {
      return bound->second;
    }
  }
  return std::nullopt;
}

auto UnitLowerer::NamedHopsAlong(
    const slang::ast::Scope& from, std::span<const WrittenStep> written,
    const slang::ast::Scope& to, const LoopSelectOf& select_of)
    -> std::optional<std::vector<DescentHop>> {
  std::vector<const slang::ast::InterfacePortSymbol*> ports;
  for (const WrittenStep& step : written) {
    if (const auto* port = PortAt(step)) ports.push_back(port);
  }
  // Each port splits the path: above it the path goes down to the scope that
  // declares it, and past it on from the instance bound there, which is the
  // one the rest of the path stands in.
  std::vector<DescentHop> hops;
  const slang::ast::Scope* standing = &from;
  const auto go_down_to = [&](const slang::ast::Scope& next) {
    auto down = NamedHopsDown(*standing, next, select_of);
    if (!down.has_value()) return false;
    std::ranges::move(*down, std::back_inserter(hops));
    return true;
  };
  for (std::size_t at = 0; at < ports.size(); ++at) {
    const slang::ast::InterfacePortSymbol& port = *ports[at];
    if (!go_down_to(*port.getParentScope())) return std::nullopt;
    auto bound = BoundInstanceHolding(
        port, at + 1 < ports.size() ? *ports[at + 1]->getParentScope() : to);
    if (!bound.has_value()) return std::nullopt;
    standing = &bound->instance->body;
    hops.emplace_back(
        NamedHop{InstanceHop{
            .onto = standing,
            .name = std::string{port.name},
            .indices = std::move(bound->selects)}});
  }
  if (!go_down_to(to)) return std::nullopt;
  return hops;
}

auto UnitLowerer::IsOwnScope(
    const WalkFrame& frame, const slang::ast::Scope& target) const -> bool {
  // A name enabling a subroutine as this unit's own passes no generate block,
  // and the front end resolves such a name only to one a scope enclosing the
  // reader declares (LRM 23.9).
  const auto hops = frame.HopsTo(LookupScopeFrame(target));
  if (!hops.has_value()) {
    throw InternalError(
        "UnitLowerer::IsOwnScope: a subroutine called as this unit's own is "
        "declared by no scope enclosing the call");
  }
  return hops->value == 0;
}

auto UnitLowerer::RouteToScopeOrRefuse(
    const WalkFrame& frame, const slang::ast::Scope& target, RouteOrigin origin,
    std::string_view name, source::Span span) -> diag::Result<ScopeRoute> {
  auto walked = RouteToScope(frame, target, std::move(origin));
  if (!walked) return std::unexpected(std::move(walked.error()));
  if (!walked->has_value()) {
    return NotReachedFromHere(frame.InternSpan(span), name);
  }
  return **std::move(walked);
}

auto UnitLowerer::RouteToScope(
    const WalkFrame& frame, const slang::ast::Scope& target, RouteOrigin origin)
    -> diag::Result<std::optional<ScopeRoute>> {
  auto selects = LoopSelects(frame, origin.written);
  if (!selects) return std::unexpected(std::move(selects.error()));
  return RouteSelecting(frame, target, std::move(origin), *selects);
}

auto UnitLowerer::RouteSelecting(
    const WalkFrame& frame, const slang::ast::Scope& target, RouteOrigin origin,
    const LoopSelectOf& select_of) -> diag::Result<std::optional<ScopeRoute>> {
  // A name that left the reader's instance starts where it landed, which is a
  // scope of whatever instance stands there rather than of this unit's own
  // object -- even where that instance is of this unit -- so every hop below it
  // is resolved against what the scope above it published.
  if (const auto* start = std::get_if<RouteStart>(&origin.start)) {
    auto below =
        NamedHopsAlong(*start->below, origin.written, target, select_of);
    if (!below.has_value()) return std::nullopt;
    return ExtendRoute(
        ScopeRoute{
            .base = start->base,
            .steps = {},
            .place =
                InPublishedScope{
                    .scope_class = start->base.scope_class, .within = {}}},
        *below);
  }

  // A name passing an interface port goes to the scope declaring the port as
  // any name goes to a scope, and on through the port from there (LRM 25.3).
  if (const auto through = std::ranges::find_if(
          origin.written,
          [](const WrittenStep& step) { return PortAt(step) != nullptr; });
      through != origin.written.end()) {
    const slang::ast::InterfacePortSymbol& port = *PortAt(*through);
    const slang::ast::Scope& holder = *port.getParentScope();
    auto past = NamedHopsAlong(
        holder, std::span(through, origin.written.end()), target, select_of);
    if (!past.has_value()) return std::nullopt;
    auto onto_holder = RouteSelecting(
        frame, holder,
        RouteOrigin{
            .start = FromReader{},
            .written = {origin.written.begin(), through}},
        select_of);
    if (!onto_holder) return std::unexpected(std::move(onto_holder.error()));
    if (!onto_holder->has_value()) return std::nullopt;
    // Where that scope is the reader's own, the port is this unit's own
    // declaration rather than what a scope published.
    if (std::holds_alternative<InOwnScope>((*onto_holder)->place)) {
      past->front() = ThroughOwnMember(
          ReservedInterfacePort(port),
          std::get<InstanceHop>(std::get<NamedHop>(past->front())));
    }
    return ExtendRoute(**std::move(onto_holder), *past);
  }

  // The scopes enclosing the reader inside the scope this unit is lowered
  // from, which are the ones a route climbs to: the route meets the target at
  // the deepest of them it shares with the reader, and a target-side hop whose
  // parent is one of them is the named child that scope exposes, which the
  // route climbs to and descends from. A name reaching a scope enclosing the
  // reader's instance starts where it landed.
  std::unordered_set<const slang::ast::Scope*> reader_ancestors;
  for (const slang::ast::Scope* s = frame.reader_scope; s != nullptr;
       s = s->asSymbol().getHierarchicalParent()) {
    reader_ancestors.insert(s);
    if (s == scope_) break;
  }

  // Walk the target's owner chain, building the descent bottom-up. Each hop's
  // addressable owned child is resolved: the instance member (not its body)
  // across a unit boundary, with the element of an instance array attached.
  //
  // A hop this unit does not declare is a step through what the scope above
  // it published (LRM 23.6, 25.10). Which scope stands above a hop is what
  // every hop before it decided, and this walk runs from the target upward, so
  // it records how the name reached each hop and leaves resolving it to a
  // forward pass over the whole descent.
  //
  // Which body a generate block is, is its object's construction data -- a
  // loop's select picks a block in each object (LRM 27.4), a conditional
  // chooses one as each object is built (LRM 27.5) -- so the hop onto one is
  // resolved against what the scope holding its construct published, as a hop
  // of another unit is, and so is every hop below it: what the reader's code
  // states of a block is what it publishes, never which body it compiled to.
  struct Level {
    std::optional<DeclaredHop> declared;
    std::optional<NamedHop> named;
    const slang::ast::Scope* above = nullptr;
    bool onto_a_block = false;
  };
  std::vector<Level> levels;
  // A block a loop's select picks is the reader's ancestor only in the
  // elaboration being lowered, so the route meets the reader no lower than
  // above every such block the name passes.
  std::unordered_set<const slang::ast::Symbol*> selected_blocks;
  for (const WrittenStep& step : origin.written) {
    if (LoopBlockSelectOf(step.element) != nullptr) {
      selected_blocks.insert(step.element.symbol);
    }
  }
  // A scope enclosing the reader is reached by climbing to it. Where it is not
  // the reader's own, what the reader states of it is what it published, as
  // of every scope a route meets the reader at above its own (below).
  if (selected_blocks.empty() && reader_ancestors.contains(&target)) {
    if (const std::optional<ScopeFrameId> target_frame =
            FindScopeFrame(target)) {
      if (const auto hops = frame.HopsTo(*target_frame)) {
        return ScopeRoute{
            .base = hir::InUnitBase{.hops = *hops},
            .steps = {},
            .place = hops->value == 0
                         ? RoutePlace{InOwnScope{}}
                         : RoutePlace{InPublishedScope{
                               .scope_class = PublishedClassOf(target),
                               .within = {}}}};
      }
    }
  }
  const slang::ast::Scope* scope = &target;
  while (scope != nullptr) {
    const slang::ast::Symbol* owned = &scope->asSymbol();
    // A route navigates the object tree, and a namespace unit -- a package (LRM
    // 26.2) or the `$unit` scope (LRM 3.12.1) -- has no instance and so no
    // object on it. Nothing declared there is reachable this way, whatever else
    // the walk would have found above it, so the walk answers with no route
    // rather than a base naming a scope the runtime never builds.
    if (owned->kind == slang::ast::SymbolKind::Package ||
        owned->kind == slang::ast::SymbolKind::CompilationUnit) {
      return std::nullopt;
    }
    // How the name reaches the hop where this unit declares nothing about it,
    // and the scope above it.
    auto [named, next] = NamedHopAbove(*scope, select_of);
    std::vector<std::uint32_t> indices;
    // The class of the unit an instance this one declares is built from, read
    // off the declaration -- this unit naming its own child. A hop it does not
    // declare is resolved against what the scope above it published instead.
    RoutePlace place = InOwnScope{};
    if (owned->kind == slang::ast::SymbolKind::InstanceBody) {
      const auto* inst =
          owned->as<slang::ast::InstanceBodySymbol>().parentInstance;
      if (inst == nullptr) return std::nullopt;
      place = InPublishedScope{
          .scope_class = ScopeClassOfInstance(*inst), .within = {}};
      // The step is the member registered for the instance, which is the whole
      // array where it is an element of one.
      indices.assign(inst->arrayPath.begin(), inst->arrayPath.end());
      owned = &OwnerOfInstance(*inst);
    }

    // The hop onto a child this unit declares, with the element of an
    // instance array this is selected after it. Which body a generate block
    // is, is its object's, so the hop onto one is the one the name writes.
    const auto obinding = LookupOwnedChildBinding(*owned);
    Level level{
        .declared = std::nullopt,
        .named = std::move(named),
        .above = next,
        .onto_a_block = false};
    if (obinding.has_value()) {
      std::visit(
          Overloaded{
              [&](hir::InstanceMemberId id) {
                level.declared = DeclaredHop{
                    .step = hir::AsPathStep(
                        hir::OwnedChildStep{.names = id, .selects = indices}),
                    .place = place};
              },
              [&](const DeclaredGenerateBlock&) { level.onto_a_block = true; }},
          obinding->child);
    }
    if (!level.declared.has_value() && !level.named.has_value()) {
      return std::nullopt;
    }
    levels.push_back(std::move(level));
    selected_blocks.erase(owned);

    // The route's first step is onto the child of the deepest scope shared
    // with the reader: the first hop whose parent scope is a reader ancestor.
    // A child whose owning scope this unit emits stays inside this unit's
    // layout: the climb to that scope is typed, and the step onto the child is
    // the route's first typed step. A scope this unit does not lay out is
    // reached from where the route starts outside the reader's instance,
    // which the caller states.
    if (next != nullptr && reader_ancestors.contains(next) &&
        selected_blocks.empty()) {
      const std::optional<ScopeFrameId> met = FindScopeFrame(*next);
      const auto hops = met.has_value() ? frame.HopsTo(*met) : std::nullopt;
      if (!hops.has_value()) return std::nullopt;
      // From the topmost hop onto a generate block down, every hop is the one
      // the scope above it published, and the walk stands on what the scope
      // holding that block's construct published to take the first of them.
      // A route meeting the reader above the reader's own scope reaches into
      // another body, whichever implementation the reader sits in, so it
      // takes every hop from what the scope it meets at published.
      std::optional<std::size_t> published_from;
      for (std::size_t at = 0; at < levels.size(); ++at) {
        if (levels[at].onto_a_block) published_from = at;
      }
      if (hops->value > 0) published_from = levels.size() - 1;
      std::vector<DescentHop> descent;
      descent.reserve(levels.size());
      for (std::size_t at = levels.size(); at-- > 0;) {
        Level& reached = levels[at];
        const bool published =
            published_from.has_value() && at <= *published_from;
        if (published || !reached.declared.has_value()) {
          if (!reached.named.has_value()) return std::nullopt;
          descent.emplace_back(*std::move(reached.named));
        } else {
          descent.emplace_back(*std::move(reached.declared));
        }
      }
      RoutePlace standing = InOwnScope{};
      if (published_from.has_value()) {
        const InPublishedScope holding = InPublishedScope{
            .scope_class = PublishedClassOf(*levels[*published_from].above),
            .within = {}};
        if (*published_from + 1 == levels.size()) {
          standing = holding;
        } else {
          auto* onto_holding = std::get_if<DeclaredHop>(
              &descent[levels.size() - 2 - *published_from]);
          if (onto_holding == nullptr) {
            throw InternalError(
                "UnitLowerer::RouteToScope: the scope holding a generate "
                "construct this unit declares is a scope this unit declares "
                "too");
          }
          onto_holding->place = holding;
        }
      }
      std::optional<Descent> descended =
          DescendFrom(std::move(standing), descent);
      if (!descended.has_value()) return std::nullopt;
      return ScopeRoute{
          .base = hir::InUnitBase{.hops = *hops},
          .steps = std::move(descended->steps),
          .place = std::move(descended->place)};
    }
    scope = next;
  }
  return std::nullopt;
}

auto UnitLowerer::ExtendRoute(ScopeRoute route, std::span<DescentHop> hops)
    -> std::optional<ScopeRoute> {
  std::optional<Descent> descended = DescendFrom(std::move(route.place), hops);
  if (!descended.has_value()) return std::nullopt;
  std::ranges::move(descended->steps, std::back_inserter(route.steps));
  route.place = std::move(descended->place);
  return route;
}

auto UnitLowerer::DescendPublished(
    hir::ScopeClassId from, const slang::ast::Scope& from_scope,
    const slang::ast::Scope& to, const LoopSelectOf& select_of)
    -> std::optional<PublishedDescent> {
  auto hops = NamedHopsDown(from_scope, to, select_of);
  if (!hops.has_value()) return std::nullopt;
  return DescendPublishedFrom(from, *hops);
}

auto UnitLowerer::DescendFrom(RoutePlace standing, std::span<DescentHop> hops)
    -> std::optional<Descent> {
  // The hops this unit declares come first, each landing where its own
  // declaration says; from the first it does not, the descent has left this
  // unit's layout and the rest is resolved against what each scope published.
  Descent descended{.steps = {}, .place = std::move(standing)};
  std::size_t at = 0;
  for (; at < hops.size(); ++at) {
    auto* declared = std::get_if<DeclaredHop>(&hops[at]);
    if (declared == nullptr) break;
    descended.place = std::move(declared->place);
    descended.steps.push_back(std::move(declared->step));
  }
  if (at == hops.size()) return descended;

  // What a scope published is what the rest is resolved against, so the walk
  // has to stand on one.
  const auto* on = std::get_if<InPublishedScope>(&descended.place);
  if (on == nullptr) return std::nullopt;
  std::vector<NamedHop> named;
  named.reserve(hops.size() - at);
  for (; at < hops.size(); ++at) {
    auto* hop = std::get_if<NamedHop>(&hops[at]);
    if (hop == nullptr) return std::nullopt;
    named.push_back(std::move(*hop));
  }
  auto published = DescendPublishedFrom(on->scope_class, named);
  if (!published.has_value()) return std::nullopt;
  for (hir::PublishedStep& step : published->steps) {
    descended.steps.push_back(hir::AsPathStep(std::move(step)));
  }
  descended.place = std::move(published->place);
  return descended;
}

auto UnitLowerer::DescendPublishedFrom(
    hir::ScopeClassId standing, std::span<NamedHop> hops)
    -> std::optional<PublishedDescent> {
  PublishedDescent descended{
      .steps = {},
      .place = InPublishedScope{.scope_class = standing, .within = {}}};
  // A hop onto an instance is a step onto the member the scope published for
  // what stands there for it, the instance, its array or a port bound to it,
  // and picks one of the objects that member's type says it stands for.
  const auto onto_instance = [&](const InPublishedScope& on,
                                 InstanceHop& instance) -> bool {
    const hir::ScopeClassSignature& record =
        unit_.scope_classes.Signature(on.scope_class);
    const auto member = record.FindMember(instance.name, record.class_path);
    if (!member.has_value()) return false;
    const auto* objects = unit_.types.Get(record.members.Get(*member).type)
                              .As<hir::UnitObjectsType>();
    if (objects == nullptr ||
        objects->ranges.size() != instance.indices.size()) {
      return false;
    }
    const hir::ScopeClassId lands_on = PublishedClassOf(*instance.onto);
    descended.steps.push_back(
        hir::PublishedStep{
            .names =
                hir::PublishedMemberRef{
                    .scope_class = on.scope_class, .member = *member},
            .selects = std::move(instance.indices)});
    descended.place = InPublishedScope{.scope_class = lands_on, .within = {}};
    return true;
  };

  // A hop into a generate block lands on the class that block was published
  // as, which this unit records under the unit holding the block. Which block
  // a construct built, and so its class, is each object's construction
  // (LRM 27.4, 27.5), so the scope the hop stands on says nothing of it; the
  // front end resolved the name to a block built where it is read, and that
  // block says what it was published as.
  const auto class_of_landing =
      [&](const InPublishedScope& on,
          const slang::ast::GenerateBlockSymbol& landed) {
        const hir::ScopeClassKey& holder =
            unit_.scope_classes.KeyOf(on.scope_class);
        return ScopeClassOf(
            holder.unit_name,
            support::Extended(holder.class_path, Names().BlockStepOf(landed)));
      };
  const auto step_into_block = [&](hir::PublishedScopeRef names,
                                   hir::ScopeClassId result_class) {
    descended.steps.push_back(
        hir::PublishedStep{.names = std::move(names), .selects = {}});
    descended.place =
        InPublishedScope{.scope_class = result_class, .within = {}};
    return true;
  };

  // A named block or subroutine is no object, so nothing below one is either
  // and no step follows it.
  for (NamedHop& hop : hops) {
    InPublishedScope& on = descended.place;
    const bool past_procedural = !on.within.empty();
    const bool resolved = std::visit(
        Overloaded{
            [&](InstanceHop& instance) {
              return !past_procedural && onto_instance(on, instance);
            },
            // A loop's block is named as the source names it, by the loop and
            // the select written for it, and the loop's member answers which
            // of the blocks the object built that is (LRM 27.4).
            [&](const LoopBlockHop& block) {
              if (past_procedural) return false;
              // The loop is published under its name (LRM 27.4).
              const auto found =
                  unit_.scope_classes.Signature(on.scope_class)
                      .loops.IdOf(
                          std::string{
                              block.block->getParentScope()->asSymbol().name});
              if (!found.has_value()) return false;
              const hir::ScopeClassId result_class =
                  class_of_landing(on, *block.block);
              return step_into_block(
                  hir::PublishedGenerateLoopRef{
                      .scope_class = on.scope_class,
                      .loop = *found,
                      .position = block.position,
                      .result_class = result_class},
                  result_class);
            },
            // The one block a construct building at most one holds is the one
            // the member published for the construct holds (LRM 27.5).
            [&](const ChosenBlockHop& block) {
              if (past_procedural) return false;
              // The construct is published by where the source wrote it (LRM
              // 27.5).
              const auto found = unit_.scope_classes.Signature(on.scope_class)
                                     .choices.IdOf(block.block->constructIndex);
              if (!found.has_value()) return false;
              const hir::ScopeClassId result_class =
                  class_of_landing(on, *block.block);
              return step_into_block(
                  hir::PublishedGenerateBlockRef{
                      .scope_class = on.scope_class,
                      .choice = *found,
                      .result_class = result_class},
                  result_class);
            },
            [&](ProceduralHop& procedural) {
              on.within.push_back(std::move(procedural.step));
              return true;
            }},
        hop);
    if (!resolved) return std::nullopt;
  }
  return descended;
}

auto UnitLowerer::NameFilledDuringElaboration(
    const slang::ast::Symbol& named) const -> const slang::ast::ValueSymbol* {
  const slang::ast::ValueSymbol* constant = DeclaredConstant(named);
  if (constant == nullptr || HeldAlike(*constant)) {
    return nullptr;
  }
  return LookupStructuralDataObjectBinding(*constant).has_value() ? constant
                                                                  : nullptr;
}

auto UnitLowerer::HeldAlike(const slang::ast::ValueSymbol& param) const
    -> bool {
  return held_alike_ != nullptr && Owns(param) &&
         held_alike_->HoldsAlike(param);
}

auto UnitLowerer::ResolvedValueOf(
    const WalkFrame& frame, const slang::ast::ValueSymbol& param) const
    -> std::optional<hir::ResolvedValueId> {
  if (frame.resolved_by_specialization == nullptr || !Owns(param) ||
      HeldAlike(param) || !IsStatedAsData(param.getType())) {
    return std::nullopt;
  }
  return frame.resolved_by_specialization->values.Intern(&param);
}

auto UnitLowerer::ReadsParameterFromCell(
    const slang::ast::ValueSymbol& param) const -> bool {
  if (NameFilledDuringElaboration(param) != nullptr) {
    return true;
  }
  return HeldByEachObject(param) && !HeldAlike(param);
}

auto UnitLowerer::ResolveValueTarget(
    const WalkFrame& frame, const slang::ast::ValueSymbol& value,
    RouteOrigin origin, source::Span span) -> diag::Result<hir::ValueTarget> {
  const auto in_namespace = [&](const slang::ast::Symbol& unit,
                                const support::QualifiedName& name)
      -> diag::Result<hir::ValueTarget> {
    return hir::ValueTarget{NamespaceValueRefOf(unit, name)};
  };
  if (const auto* unit = DeclaringNamespaceUnit(value)) {
    return in_namespace(
        *unit, support::UnqualifiedName(std::string{value.name}));
  }
  const auto routed = [&] -> diag::Result<hir::ValueTarget> {
    auto route = TranslateReferenceRoute(frame, value, std::move(origin), span);
    if (!route) return std::unexpected(std::move(route.error()));
    return hir::ValueTarget{*std::move(route)};
  };

  // A static variable of a class's or a namespace's subroutine (LRM 6.21) is
  // that one's storage as its static properties or its variables are, so
  // every name reaching one -- the subroutine's own, a sibling's, another
  // unit's, whatever path spelled it -- reaches it the way it reaches the
  // class's or the namespace's own. One a design element's body writes is a
  // variable of the scope and is routed.
  std::optional<QualifiedStatic> qualified = QualifiedStaticOf(value);
  if (!qualified.has_value()) return routed();
  return std::visit(
      Overloaded{
          [&](const DeclaredInClass& by) {
            return ResolveClassStatic(frame, *by.cls, qualified->name, span);
          },
          [&](const DeclaredInNamespace& by) {
            return in_namespace(*by.unit, qualified->name);
          }},
      qualified->context);
}

auto UnitLowerer::NamespaceValueRefOf(
    const slang::ast::Symbol& unit, const support::QualifiedName& name)
    -> hir::NamespaceValueRef {
  // A namespace has no instance, so its cell is reached as the namespace's
  // own rather than by a route out of the reader's storage (LRM 26.2, 3.12.1),
  // from another unit and from the namespace's own bodies alike.
  const hir::NamespaceId owner = NamespaceOf(unit);
  const std::optional<hir::NamespaceVariableId> variable =
      unit_.namespaces.Declaration(owner).variables.IdOf(name);
  if (!variable.has_value()) {
    throw InternalError(
        std::format(
            "UnitLowerer::NamespaceValueRefOf: '{}' keeps '{}' and published "
            "no such variable -- please report this as a bug",
            unit_.namespaces.KeyOf(owner).unit_name, support::DisplayOf(name)));
  }
  return hir::NamespaceValueRef{.owner = owner, .variable = *variable};
}

auto UnitLowerer::PublishedClassOf(const slang::ast::Scope& scope)
    -> hir::ScopeClassId {
  // The one the unit of the instance holding `scope` published the scope as,
  // which this unit names the way that unit does -- this unit itself included.
  const hir::ScopeClassKey key = PublishedClassKeyOf(scope);
  return ScopeClassOf(key.unit_name, key.class_path);
}

auto UnitLowerer::PublishedClassKeyOf(const slang::ast::Scope& scope) const
    -> hir::ScopeClassKey {
  return hir::ScopeClassKey{
      .unit_name = Names().NameOf(InstanceHolding(scope)),
      .class_path = DefPathOf(scope.asSymbol(), Names())};
}

auto UnitLowerer::StartInEnclosing(const slang::ast::Scope& scope)
    -> RouteStart {
  const hir::ScopeClassKey landed = PublishedClassKeyOf(scope);
  // The scopes of that class the search passed on its way out of the instance
  // this lowering is of. The front end shares no body a name leaves with any
  // other instance, so where the search went is this instance's alone.
  hir::ScopesPassed passed;
  for (const slang::ast::Scope* level =
           InstantiationOf(
               home_->asSymbol().as<slang::ast::InstanceBodySymbol>())
               .getHierarchicalParent();
       level != nullptr && level != &scope;
       level = level->asSymbol().getHierarchicalParent()) {
    const slang::ast::SymbolKind kind = level->asSymbol().kind;
    if (kind != slang::ast::SymbolKind::InstanceBody &&
        kind != slang::ast::SymbolKind::GenerateBlock) {
      continue;
    }
    if (PublishedClassKeyOf(*level) == landed) ++passed.value;
  }
  return RouteStart{
      .below = &scope,
      .base = hir::EnclosingScopeBase{
          .scope_class = ScopeClassOf(landed.unit_name, landed.class_path),
          .passed = passed}};
}

auto UnitLowerer::ThroughOwnMember(
    hir::InterfacePortId member, const InstanceHop& hop) -> DeclaredHop {
  return DeclaredHop{
      .step = hir::PathStep{.names = member, .selects = hop.indices},
      .place = InPublishedScope{
          .scope_class = PublishedClassOf(*hop.onto), .within = {}}};
}

auto UnitLowerer::RouteThroughMembers(
    const WalkFrame& frame, const ThroughMembers& path,
    const slang::ast::Scope& target)
    -> diag::Result<std::optional<ScopeRoute>> {
  auto onto_reader = RouteToScope(
      frame, *scope_, RouteOrigin{.start = FromReader{}, .written = {}});
  if (!onto_reader) return std::unexpected(std::move(onto_reader.error()));
  if (!onto_reader->has_value()) return std::nullopt;

  // The first member is one this unit declares, and the rest are ones the
  // instance reached there published.
  const bool in_own_scope =
      std::holds_alternative<InOwnScope>((*onto_reader)->place);
  const slang::ast::Scope* standing = scope_;
  std::vector<DescentHop> hops;
  for (const ReachStep& step : path) {
    auto [hop, own] = std::visit(
        Overloaded{
            [&](const PortPassed& passed) {
              auto bound = BoundInstanceHolding(*passed.port, *passed.onto);
              if (!bound.has_value()) {
                throw InternalError(
                    "UnitLowerer::RouteThroughMembers: a path goes on from an "
                    "instance bound to the port it passes");
              }
              return std::pair{
                  InstanceHop{
                      .onto = passed.onto,
                      .name = std::string{passed.port->name},
                      .indices = std::move(bound->selects)},
                  standing == scope_ && in_own_scope
                      ? std::optional{ReservedInterfacePort(*passed.port)}
                      : std::nullopt};
            },
            [&](const HandedScopePassed& passed) {
              return std::pair{
                  InstanceHop{
                      .onto = passed.onto,
                      .name = HandedScopeName(passed.position),
                      .indices = {}},
                  standing == scope_ && in_own_scope
                      ? std::optional{ReservedHandedScope(passed.position)}
                      : std::nullopt};
            }},
        step);
    standing = hop.onto;
    if (own.has_value()) {
      hops.emplace_back(ThroughOwnMember(*own, hop));
    } else {
      hops.emplace_back(NamedHop{std::move(hop)});
    }
  }
  auto select_of = LoopSelects(frame, {});
  if (!select_of) return std::unexpected(std::move(select_of.error()));
  auto down = NamedHopsDown(*standing, target, *select_of);
  if (!down.has_value()) return std::nullopt;
  std::ranges::move(*down, std::back_inserter(hops));
  return ExtendRoute(**std::move(onto_reader), hops);
}

auto UnitLowerer::RouteToInstance(
    const WalkFrame& frame, const slang::ast::Scope& scope)
    -> diag::Result<std::optional<ScopeRoute>> {
  // A type of the reader's own instance, or of one standing in it, is reached
  // the way a name written there is.
  const auto from_reader = [&] {
    return RouteToScope(
        frame, scope, RouteOrigin{.start = FromReader{}, .written = {}});
  };
  if (!LaidOutByAnotherUnit(scope)) return from_reader();
  // A unit that is no design element has no instance to start from.
  if (!hir::RootsAnObject(unit_.definition)) return std::nullopt;
  const std::optional<ReachPath>& path = environment_.ReachOf(scope);
  if (!path.has_value()) return std::nullopt;
  return std::visit(
      Overloaded{
          [&](const ThroughMembers& through) {
            return through.empty() ? from_reader()
                                   : RouteThroughMembers(frame, through, scope);
          },
          [&](const FromLanding& from) {
            return RouteToScope(
                frame, scope,
                RouteOrigin{
                    .start = StartInEnclosing(*from.scope), .written = {}});
          }},
      *path);
}

auto UnitLowerer::ReachInstance(
    const slang::ast::Scope& scope, const WalkFrame& frame, source::Span span)
    -> diag::Result<hir::InstanceReach> {
  // A scope enclosing the reader is open while the reader lowers, and is
  // climbed to; any other is reached as a type of another instance is.
  if (const std::optional<ScopeFrameId> held = FindScopeFrame(scope)) {
    if (const auto hops = frame.HopsTo(*held)) {
      return hir::InstanceReach{*hops};
    }
  }
  auto walked = RouteToInstance(frame, scope);
  if (!walked) return std::unexpected(std::move(walked.error()));
  std::optional<ScopeRoute> route = *std::move(walked);
  const auto* on = route.has_value()
                       ? std::get_if<InPublishedScope>(&route->place)
                       : nullptr;
  if (on == nullptr) {
    return InstanceOfTypeNotReached(frame.InternSpan(span), scope);
  }
  const hir::TypeId object_type = ScopeClassTypeOf(on->scope_class);
  return hir::InstanceReach{
      MakeRoutedObjectRef(frame.Current(), *std::move(route), object_type)};
}

auto UnitLowerer::ReachDeclarer(
    const slang::ast::CovergroupType& covergroup, const WalkFrame& frame,
    source::Span span) -> diag::Result<std::optional<hir::DeclarerReach>> {
  if (DeclaredInAnInstance(covergroup)) {
    return ReachInstance(ReplicatingScope(covergroup), frame, span)
        .transform([](hir::InstanceReach&& reach) {
          return std::optional{hir::DeclarerReach{std::move(reach)}};
        });
  }
  const slang::ast::ClassType* embedding = EmbeddingOf(covergroup);
  if (embedding == nullptr) return std::nullopt;
  return RunTimeClassOf(*embedding, frame, span)
      .transform([](std::optional<hir::RunTimeClassReach>&& reach) {
        return std::move(reach).transform([](hir::RunTimeClassReach&& cls) {
          return hir::DeclarerReach{std::move(cls)};
        });
      });
}

namespace {

// The class whose body stands at `frame`, a body of a covergroup the class
// embeds being one of them (LRM 19.4), and none for a body of no class.
auto ClassTheBodyIsOf(const WalkFrame& frame) -> const slang::ast::ClassType* {
  if (frame.procedural_scope_owner == nullptr) return nullptr;
  const slang::ast::Symbol& owner = frame.procedural_scope_owner->asSymbol();
  if (const auto* covergroup = owner.as_if<slang::ast::CovergroupType>()) {
    return EmbeddingOf(*covergroup);
  }
  return owner.as_if<slang::ast::ClassType>();
}

}  // namespace

auto UnitLowerer::StatedRunTimeClassNameOf(const slang::ast::ClassType& cls)
    const -> std::optional<hir::StatedRunTimeClassName> {
  switch (RunTimeClassMakerOf(cls)) {
    case hir::RunTimeClassMaker::kNone:
    case hir::RunTimeClassMaker::kInstance:
      return std::nullopt;
    case hir::RunTimeClassMaker::kProgram: {
      std::string specialization =
          CompilationUnitName(UnitHomeOf(cls), Names());
      support::DefPath class_path = DefPathOf(cls, Names());
      if (InstancesOf(cls).empty()) {
        return hir::ProgramRunTimeClass{
            .specialization = std::move(specialization),
            .class_path = std::move(class_path)};
      }
      return hir::RunTimeClassPattern{
          .specialization = std::move(specialization),
          .class_path = std::move(class_path)};
    }
  }
  throw InternalError(
      "UnitLowerer::StatedRunTimeClassNameOf: unknown RunTimeClassMaker");
}

auto UnitLowerer::RunTimeClassNamedBy(
    const slang::ast::ClassType& naming, const slang::ast::ClassType& cls,
    source::Span span)
    -> diag::Result<std::optional<hir::RunTimeClassReference>> {
  if (ImportedLibraryClassOf(cls).has_value() ||
      RunTimeClassMakerOf(cls) == hir::RunTimeClassMaker::kNone) {
    return std::nullopt;
  }
  std::optional<hir::StatedRunTimeClassName> stated =
      StatedRunTimeClassNameOf(cls);
  std::optional<hir::RunTimeClassPattern> pattern;
  if (stated.has_value()) {
    if (auto* whole = std::get_if<hir::ProgramRunTimeClass>(&*stated)) {
      return hir::RunTimeClassReference{std::move(*whole)};
    }
    pattern = std::get<hir::RunTimeClassPattern>(*std::move(stated));
  }
  auto id = ResolveClass(cls, span);
  if (!id) return std::unexpected(std::move(id.error()));
  hir::RunTimeClassOnInstances named{
      .cls = unit_.classes.KeyOf(*id),
      .pattern = std::move(pattern),
      .positions = {}};
  // Every instance of the design a type `naming` names belongs to is one
  // `naming` is applied to, since the namespace holding it names no instance of
  // its own (LRM 26.3). A type named through a virtual interface is of an
  // interface and its parameters alone, which `naming` may be applied to
  // without any instance (LRM 25.9).
  const TypeInstances applied_to = InstancesOf(naming);
  for (const slang::ast::Scope* instance : InstancesOf(cls)) {
    const std::optional<hir::InstancePosition> found =
        applied_to.Find(instance);
    if (!found.has_value()) {
      if (VirtualInterfaceInstanceOf(InstanceHolding(*instance)) != nullptr) {
        return InstanceOfTypeNotReached(InternSpan(span), *instance);
      }
      throw InternalError(
          "UnitLowerer::RunTimeClassNamedBy: a class a namespace holds names a "
          "type of an instance the class is not applied to -- please report "
          "this as a bug");
    }
    named.positions.push_back(*found);
  }
  return hir::RunTimeClassReference{std::move(named)};
}

auto UnitLowerer::RunTimeClassOf(
    const slang::ast::ClassType& cls, const WalkFrame& frame, source::Span span)
    -> diag::Result<std::optional<hir::RunTimeClassReach>> {
  // A class the runtime library defines has none.
  if (ImportedLibraryClassOf(cls).has_value() ||
      RunTimeClassMakerOf(cls) == hir::RunTimeClassMaker::kNone) {
    return std::nullopt;
  }
  // The code of a specialization is not its alone, so its own run-time class
  // resolves the one named.
  const slang::ast::ClassType* own = ClassTheBodyIsOf(frame);
  if (frame.run_time_class_references != nullptr && own != nullptr &&
      RunTimeClassMakerOf(*own) != hir::RunTimeClassMaker::kNone) {
    auto named = RunTimeClassNamedBy(*own, cls, span);
    if (!named) return std::unexpected(std::move(named.error()));
    return hir::RunTimeClassReach{hir::ClassRunTimeClass{
        .reference = frame.run_time_class_references->Intern(
            std::move(named->value()))}};
  }

  // Any other body is one body, which names one of no instance outright.
  std::optional<hir::StatedRunTimeClassName> stated =
      StatedRunTimeClassNameOf(cls);
  if (stated.has_value()) {
    if (auto* whole = std::get_if<hir::ProgramRunTimeClass>(&*stated)) {
      return hir::RunTimeClassReach{std::move(*whole)};
    }
  }
  if (frame.run_time_class_references != nullptr) {
    throw InternalError(
        "UnitLowerer::RunTimeClassOf: a body outside every scope of the design "
        "hierarchy names a class of instances, and is no body of a class of "
        "any -- please report this as a bug");
  }
  // A class an instance's class declares is a type of the same instance, its
  // static properties given their values whether or not anything names it (LRM
  // 10.5), so it is made wherever the class declaring it is; a pattern states
  // those declared in its class itself.
  if (!stated.has_value()) {
    for (const slang::ast::ClassType& nested :
         MembersOfType<slang::ast::ClassType>(cls)) {
      auto made = RunTimeClassOf(nested, frame, span);
      if (!made) return std::unexpected(std::move(made.error()));
    }
  }
  // It names one of instances as one the scope it stands in loads, from where
  // it reaches each instance.
  auto id = ResolveClass(cls, span);
  if (!id) return std::unexpected(std::move(id.error()));
  hir::ScopeRunTimeClassSlot slot{
      .cls = *id, .pattern = std::nullopt, .instances = {}};
  if (stated.has_value()) {
    slot.pattern = std::get<hir::RunTimeClassPattern>(*std::move(stated));
  }
  for (const slang::ast::Scope* instance : InstancesOf(cls)) {
    auto reached = ReachInstance(*instance, frame, span);
    if (!reached) return std::unexpected(std::move(reached.error()));
    slot.instances.push_back(*std::move(reached));
  }
  return hir::RunTimeClassReach{hir::ScopeRunTimeClass{
      .slot =
          RoutesOf(frame.Current()).run_time_classes.Intern(std::move(slot))}};
}

auto UnitLowerer::LoadSpecializationsNamedIn(
    const slang::ast::Scope& holder, const WalkFrame& frame, source::Span span)
    -> diag::Result<void> {
  // The order the front end resolves names in follows what asked it first,
  // anywhere in the design, so they are taken in the order of their names.
  std::vector<std::pair<DeclarationName, const slang::ast::ClassType*>> named;
  for (const slang::ast::ClassType* cls :
       facts_.SpecializationsNamedIn(holder)) {
    named.emplace_back(DeclarationNameOf(*cls, Names()), cls);
  }
  std::ranges::stable_sort(
      named, {},
      [](const auto& entry) -> const DeclarationName& { return entry.first; });
  for (const auto& [name, cls] : named) {
    if (auto made = RunTimeClassOf(*cls, frame, span); !made) {
      return std::unexpected(std::move(made.error()));
    }
  }
  return {};
}

auto UnitLowerer::ClassNamedBy(
    const slang::ast::ClassType& cls, const WalkFrame& frame, source::Span span)
    -> diag::Result<std::optional<hir::ClassReach>> {
  auto settled = SettledBySpecialization(cls, frame, span);
  if (!settled) return std::unexpected(std::move(settled.error()));
  if (settled->has_value()) {
    return hir::ClassReach{hir::ResolvedDefinition{
        .position =
            frame.resolved_by_specialization->definitions.Intern(**settled)}};
  }
  auto run_time_class = RunTimeClassOf(cls, frame, span);
  if (!run_time_class) {
    return std::unexpected(std::move(run_time_class.error()));
  }
  return std::move(*run_time_class)
      .transform([](hir::RunTimeClassReach&& reach) {
        return hir::ClassReach{std::move(reach)};
      });
}

namespace {

// The constructor `cls`, a class a `new` constructs an object of, declares.
auto ConstructorPublishedOf(const hir::ClassDeclaration& cls)
    -> const hir::DeclaredConstructor& {
  if (!cls.constructor.has_value()) {
    throw InternalError(
        "ConstructorPublishedOf: an interface class is never constructed (LRM "
        "8.26.5) -- please report this as a bug");
  }
  return *cls.constructor;
}

}  // namespace

auto UnitLowerer::SettledBySpecialization(
    const slang::ast::ClassType& cls, const WalkFrame& frame, source::Span span)
    -> diag::Result<std::optional<NamedClass>> {
  if (frame.resolved_by_specialization == nullptr ||
      frame.resolved_by_specialization->of->isDerivedFrom(cls) ||
      ImportedLibraryClassOf(cls).has_value()) {
    return std::nullopt;
  }
  auto id = ResolveClass(cls, span);
  if (!id) return std::unexpected(std::move(id.error()));
  if (unit_.classes.IsOwn(*id)) return std::nullopt;
  auto run_time_class =
      RunTimeClassNamedBy(*frame.resolved_by_specialization->of, cls, span);
  if (!run_time_class) {
    return std::unexpected(std::move(run_time_class.error()));
  }
  return NamedClass{.cls = *id, .run_time_class = *std::move(run_time_class)};
}

auto UnitLowerer::StaticMethodOf(
    const slang::ast::ClassType& cls, hir::MethodId method,
    const WalkFrame& frame, source::Span span)
    -> diag::Result<hir::StaticMethodRef> {
  auto settled = SettledBySpecialization(cls, frame, span);
  if (!settled) return std::unexpected(std::move(settled.error()));
  if (settled->has_value() && !PublishedClassOf((*settled)->cls)
                                   .declaration->methods.Get(method)
                                   .prototype.interface.track_caller) {
    return hir::ResolvedMethodCallRef{
        .method = ResolveMethod(
            *frame.resolved_by_specialization, **settled, method)};
  }
  auto id = ResolveClass(cls, span);
  if (!id) return std::unexpected(std::move(id.error()));
  auto run_time_class = RunTimeClassOf(cls, frame, span);
  if (!run_time_class) {
    return std::unexpected(std::move(run_time_class.error()));
  }
  return hir::StaticMethodCallRef{
      .callee = {.owner = *id, .method = method},
      .run_time_class = *std::move(run_time_class)};
}

auto UnitLowerer::ResolvedConstructionOf(
    const slang::ast::ClassType& cls, const WalkFrame& frame, source::Span span)
    -> diag::Result<std::optional<hir::ResolvedConstruction>> {
  auto settled = SettledBySpecialization(cls, frame, span);
  if (!settled) return std::unexpected(std::move(settled.error()));
  if (!settled->has_value()) return std::nullopt;
  if (ConstructorPublishedOf(*PublishedClassOf((*settled)->cls).declaration)
          .interface.track_caller) {
    return std::nullopt;
  }
  ResolvedBySpecialization& resolved = *frame.resolved_by_specialization;
  auto constructor = ResolveConstructor(resolved, cls, **settled, span);
  if (!constructor) return std::unexpected(std::move(constructor.error()));
  return hir::ResolvedConstruction{
      .definition = {.position = resolved.definitions.Intern(**settled)},
      .constructor = *constructor};
}

auto UnitLowerer::NamedInLineage(
    const slang::ast::ClassType& naming, const slang::ast::ClassType& cls,
    hir::ClassId declaring, source::Span span) -> diag::Result<NamedClass> {
  for (const slang::ast::Type* at = &cls; at != nullptr;) {
    const auto& level = at->getCanonicalType().as<slang::ast::ClassType>();
    auto id = ResolveClass(level, span);
    if (!id) return std::unexpected(std::move(id.error()));
    if (*id == declaring) {
      auto run_time_class = RunTimeClassNamedBy(naming, level, span);
      if (!run_time_class) {
        return std::unexpected(std::move(run_time_class.error()));
      }
      return NamedClass{
          .cls = *id, .run_time_class = *std::move(run_time_class)};
    }
    at = level.getBaseClass();
  }
  throw InternalError(
      "UnitLowerer::NamedInLineage: a class takes a member of a class it does "
      "not extend -- please report this as a bug");
}

auto UnitLowerer::ResolveConstructor(
    ResolvedBySpecialization& resolved, const slang::ast::ClassType& cls,
    const NamedClass& named, source::Span span)
    -> diag::Result<hir::ResolvedMethodId> {
  const MethodOfClass constructor{.of = named, .name = std::nullopt};
  if (const auto known = resolved.methods.Find(constructor)) return *known;

  const PublishedClass published = PublishedClassOf(named.cls);
  const hir::DeclaredConstructor& declared =
      ConstructorPublishedOf(*published.declaration);
  hir::TypeImporter importer = ReadingImporter(*published.signature);
  // A default comes from the class that wrote it, which one a `default`
  // keyword took is of a class this one extends (LRM 8.17).
  std::vector<std::optional<hir::ResolvedMethodId>> defaults;
  for (const std::optional<hir::ClassMethodTarget>& evaluator :
       declared.defaults) {
    if (!evaluator.has_value()) {
      defaults.emplace_back(std::nullopt);
      continue;
    }
    auto writer = NamedInLineage(
        *resolved.of, cls, importer.ImportClass(evaluator->owner), span);
    if (!writer) return std::unexpected(std::move(writer.error()));
    defaults.emplace_back(ResolveMethod(resolved, *writer, evaluator->method));
  }
  resolved.relied_on.methods.Add(
      hir::ResolvedMethod{
          .prototype =
              hir::SubroutinePrototype{
                  .name = "new",
                  .interface =
                      hir::ImportCalleeInterface(importer, declared.interface),
                  .result_type = unit_.builtins.void_type},
          .defaults = std::move(defaults),
          .lead = hir::ResolvedMethodLead::kObject});
  return resolved.methods.Intern(constructor);
}

namespace {

// What the method `method` of the class `cls` is entered with ahead of its
// formals.
auto LeadOf(const hir::ClassDeclaration& cls, const hir::DeclaredMethod& method)
    -> hir::ResolvedMethodLead {
  if (!std::holds_alternative<hir::TypeAssociated>(method.dispatch)) {
    return hir::ResolvedMethodLead::kObject;
  }
  return hir::HasRunTimeClass(cls) ? hir::ResolvedMethodLead::kRunTimeClass
                                   : hir::ResolvedMethodLead::kNone;
}

}  // namespace

auto UnitLowerer::ResolveMethod(
    ResolvedBySpecialization& resolved, const NamedClass& cls,
    hir::MethodId method) -> hir::ResolvedMethodId {
  const PublishedClass published = PublishedClassOf(cls.cls);
  const hir::DeclaredMethod& declared =
      published.declaration->methods.Get(method);
  const MethodOfClass named{.of = cls, .name = declared.prototype.name};
  if (const auto known = resolved.methods.Find(named)) return *known;

  std::vector<std::optional<hir::ResolvedMethodId>> defaults;
  for (const std::optional<hir::MethodId>& evaluator : declared.defaults) {
    defaults.push_back(evaluator.transform([&](hir::MethodId evaluating) {
      return ResolveMethod(resolved, cls, evaluating);
    }));
  }
  hir::TypeImporter importer = ReadingImporter(*published.signature);
  resolved.relied_on.methods.Add(
      hir::ResolvedMethod{
          .prototype = hir::ImportCallable(importer, declared.prototype),
          .defaults = std::move(defaults),
          .lead = LeadOf(*published.declaration, declared)});
  return resolved.methods.Intern(named);
}

void UnitLowerer::StateResolved(
    const ResolvedBySpecialization& resolved,
    hir::StatedRunTimeClass& stated) const {
  for (const NamedClass& named : resolved.definitions) {
    stated.definitions.push_back(
        hir::StatedClass{
            .cls = unit_.classes.KeyOf(named.cls),
            .run_time_class = named.run_time_class});
  }
  for (const auto& [method, called] :
       std::views::zip(resolved.methods, resolved.relied_on.methods)) {
    stated.methods.push_back(
        hir::StatedMethod{
            .cls = unit_.classes.KeyOf(method.of.cls),
            .name = method.name,
            .kind = called.prototype.interface.kind,
            .run_time_class =
                called.lead == hir::ResolvedMethodLead::kRunTimeClass
                    ? method.of.run_time_class
                    : std::nullopt});
  }
  for (const StaticOfClass& property : resolved.statics) {
    const hir::ClassId cls = property.of.cls;
    if (!property.of.run_time_class.has_value()) {
      stated.statics.emplace_back(
          hir::StatedStaticOfClass{
              .cls = unit_.classes.KeyOf(cls), .name = property.name});
      continue;
    }
    stated.statics.emplace_back(
        hir::StatedStaticOfRunTimeClass{
            .run_time_class = *property.of.run_time_class,
            .property = Positioned(
                cls, support::DisplayOf(property.name),
                PublishedClassOf(cls).declaration->static_properties.IdOf(
                    property.name))});
  }
}

auto UnitLowerer::ResolveStatic(
    ResolvedBySpecialization& resolved, const NamedClass& cls,
    const support::QualifiedName& name) -> hir::ResolvedStaticId {
  const StaticOfClass named{.of = cls, .name = name};
  if (const auto known = resolved.statics.Find(named)) return *known;

  const PublishedClass published = PublishedClassOf(cls.cls);
  const hir::DeclaredStaticProperties& statics =
      published.declaration->static_properties;
  hir::DeclaredStatic taken = statics.Get(
      Positioned(cls.cls, support::DisplayOf(name), statics.IdOf(name)));
  taken.type = ReadingImporter(*published.signature).Import(taken.type);
  resolved.relied_on.statics.Add(std::move(taken));
  return resolved.statics.Intern(named);
}

auto UnitLowerer::ResolveStaticPropertyTarget(
    const WalkFrame& frame, const slang::ast::ClassPropertySymbol& prop,
    source::Span span) -> diag::Result<hir::ValueTarget> {
  return ResolveClassStatic(
      frame, prop.getParentScope()->asSymbol().as<slang::ast::ClassType>(),
      support::UnqualifiedName(std::string{prop.name}), span);
}

auto UnitLowerer::ResolveClassStatic(
    const WalkFrame& frame, const slang::ast::ClassType& owner_class,
    const support::QualifiedName& name, source::Span span)
    -> diag::Result<hir::ValueTarget> {
  auto settled = SettledBySpecialization(owner_class, frame, span);
  if (!settled) return std::unexpected(std::move(settled.error()));
  if (settled->has_value()) {
    return hir::ValueTarget{hir::StaticPropertyRef{
        .target = hir::ResolvedStaticTarget{
            .position = ResolveStatic(
                *frame.resolved_by_specialization, **settled, name)}}};
  }
  auto owner = ResolveClass(owner_class, span);
  if (!owner) return std::unexpected(std::move(owner.error()));
  // The cell is named by the class and the variable's position in its
  // declaration. A class with run-time classes keeps one for each (LRM 6.22,
  // 8.25), so the reference names the run-time class too; any other keeps one,
  // whichever unit declares it.
  const hir::ClassStaticPropertyTarget property{
      .owner = *owner, .prop = StaticPropertyPositionOf(*owner, name)};
  auto run_time_class = RunTimeClassOf(owner_class, frame, span);
  if (!run_time_class) {
    return std::unexpected(std::move(run_time_class.error()));
  }
  if (!run_time_class->has_value()) {
    return hir::ValueTarget{hir::StaticPropertyRef{.target = property}};
  }
  return hir::ValueTarget{hir::StaticPropertyRef{
      .target = hir::RunTimeClassStaticTarget{
          .property = property,
          .run_time_class = **std::move(run_time_class)}}};
}

auto UnitLowerer::ObservedThroughModport(
    const slang::ast::ModportPortSymbol& offered, const WalkFrame& frame,
    RouteOrigin origin, source::Span span) -> diag::Result<ObservedViewName> {
  const slang::ast::Scope* view = offered.getParentScope();
  if (view == nullptr) {
    throw InternalError(
        "UnitLowerer::ObservedThroughModport: a name a view offers is declared "
        "by the view");
  }

  // The interface instance is reached from where the name started (LRM 23.8,
  // 25.3), as any name on it is.
  auto walked = RouteToScope(
      frame, *view->asSymbol().getParentScope(), std::move(origin));
  if (!walked) return std::unexpected(std::move(walked.error()));
  std::optional<ScopeRoute> reached = *std::move(walked);
  const auto* on = reached.has_value()
                       ? std::get_if<InPublishedScope>(&reached->place)
                       : nullptr;
  if (on == nullptr) {
    return NotReachedFromHere(frame.InternSpan(span), offered.name);
  }
  const ScopeRoute& route = *reached;
  const hir::ScopeClassId scope_class = on->scope_class;
  const hir::ViewDefinedName& meaning =
      unit_.scope_classes.Signature(scope_class)
          .ViewName(PublishedViewNameOf(
              *this, scope_class, view->asSymbol().name, offered.name));
  return ObservedViewName{
      .meaning = &meaning,
      .members = WholeMembersAlong(
          frame, route, scope_class, hir::WatchedMembers(meaning))};
}

auto UnitLowerer::ViewPlaceRouteOf(const WalkFrame& frame, hir::ExprId expr)
    -> const hir::ViewPlaceRoute& {
  const hir::Expr* reached = &frame.Exprs().Get(expr);
  while (true) {
    if (const auto* element =
            std::get_if<hir::ElementSelectExpr>(&reached->data)) {
      reached = &frame.Exprs().Get(element->base_value);
    } else if (
        const auto* range = std::get_if<hir::RangeSelectExpr>(&reached->data)) {
      reached = &frame.Exprs().Get(range->base_value);
    } else if (
        const auto* member =
            std::get_if<hir::MemberAccessExpr>(&reached->data)) {
      reached = &frame.Exprs().Get(member->base_value);
    } else {
      break;
    }
  }
  const auto* primary = std::get_if<hir::PrimaryExpr>(&reached->data);
  const auto* use = primary == nullptr
                        ? nullptr
                        : std::get_if<hir::RoutedViewPlaceRef>(&primary->data);
  if (use == nullptr) {
    throw InternalError(
        "UnitLowerer::ViewPlaceRouteOf: a use of a name designating storage "
        "selects from the routed use of that name");
  }
  return RoutesOf(frame.Current()).view_places.Get(use->id);
}

auto UnitLowerer::WholeMembersAlong(
    const WalkFrame& frame, const ScopeRoute& route,
    hir::ScopeClassId scope_class,
    std::span<const hir::PublishedMemberId> members)
    -> std::vector<hir::StaticPrefix> {
  std::vector<hir::StaticPrefix> watched;
  watched.reserve(members.size());
  for (const hir::PublishedMemberId id : members) {
    const ScopeFrameId owner_frame = frame.Current();
    watched.push_back(
        hir::StaticPrefix{
            .cell = RoutedMemberCell(
                owner_frame,
                hir::ValueRoute{
                    .base = route.base,
                    .steps = route.steps,
                    .leaf = PublishedMemberLeafOf(scope_class, id)}),
            .part = hir::WholeCell{}});
  }
  return watched;
}

auto UnitLowerer::PublishedClockingEntries(
    const WalkFrame& frame, const ClockOfAnotherInstance& clock,
    source::Span span) -> diag::Result<std::vector<hir::EventEntry>> {
  const slang::ast::Scope* declared_in = clock.block->getParentScope();
  if (declared_in == nullptr) {
    throw InternalError(
        "UnitLowerer::PublishedClockingEntries: a clocking block stands in no "
        "scope");
  }
  // The instance declaring the block is reached the way a name in a body the
  // block declares reaches it (LRM 16.8).
  auto walked =
      RouteToScope(frame, *declared_in, StartOf(frame, *clock.block, {}));
  if (!walked) return std::unexpected(std::move(walked.error()));
  std::optional<ScopeRoute> reached = *std::move(walked);
  const auto* on = reached.has_value()
                       ? std::get_if<InPublishedScope>(&reached->place)
                       : nullptr;
  if (on == nullptr) {
    return NotReachedFromHere(frame.InternSpan(span), clock.block->name);
  }
  const ScopeRoute& route = *reached;
  const hir::ScopeClassId scope_class = on->scope_class;
  const hir::ScopeClassSignature& declaring =
      unit_.scope_classes.Signature(scope_class);
  const std::optional<hir::PublishedClockingBlockId> published =
      declaring.clocking_blocks.IdOf(std::string{clock.block->name});
  if (!published.has_value()) {
    throw InternalError(
        "UnitLowerer::PublishedClockingEntries: a scope publishes every named "
        "clocking block it declares");
  }
  const hir::PublishedClockingBlock* block =
      &declaring.clocking_blocks.Get(*published);

  // What the scope evaluates for the block, asked of the object the route
  // reaches.
  const auto evaluated = [&](hir::PublishedCallableId callable) {
    const ScopeFrameId owner_frame = frame.Current();
    const hir::RoutedObjectRef receiver =
        MakeRoutedObjectRef(owner_frame, route, ScopeClassTypeOf(scope_class));
    return frame.Exprs().Add(
        hir::Expr{
            .type = declaring.callables.Get(callable).prototype.result_type,
            .data =
                hir::CallExpr{
                    .callee =
                        hir::PublishedScopeMethodRef{
                            .receiver = receiver,
                            .scope_class = scope_class,
                            .callable = callable,
                            .view_name = std::nullopt},
                    .arguments = {}},
            .span = frame.InternSpan(span)});
  };
  std::vector<hir::EventEntry> entries;
  entries.reserve(block->events.size());
  for (const hir::PublishedClockingEntry& event : block->events) {
    const hir::ExprId operand = evaluated(event.evaluate);
    auto occurrence = std::visit(
        Overloaded{
            [&](const hir::PublishedClockingChange& change)
                -> std::variant<hir::ValueChange, hir::NamedEventTrigger> {
              return hir::ValueChange{
                  .signal = operand,
                  .edge = change.edge,
                  .cells = WholeMembersAlong(
                      frame, route, scope_class, change.observes)};
            },
            [&](const hir::PublishedClockingTrigger&)
                -> std::variant<hir::ValueChange, hir::NamedEventTrigger> {
              return hir::NamedEventTrigger{.event = operand};
            }},
        event.occurrence);
    entries.push_back(
        hir::EventEntry{
            .occurrence = std::move(occurrence),
            .condition = event.condition.has_value()
                             ? std::optional{evaluated(*event.condition)}
                             : std::nullopt});
  }
  return entries;
}

namespace {

// The select a static prefix names its cell's part by, as the text wrote it
// and as it is lowered, and what of the part its reader is told of: the edge a
// wait on it waits for where it is that wait's operand, otherwise any change.
struct NamedSelect {
  const slang::ast::Expression* written;
  hir::ExprId lowered;
  support::EventEdge watched_for;
};

// The part of a cell an access names: all of it, or what a select names.
using NamedPart = std::variant<hir::WholeCell, NamedSelect>;

// Whether `symbol` is a formal a call binds to its actual's own storage (LRM
// 13.5.2).
auto IsBoundByACall(const slang::ast::ValueSymbol& symbol) -> bool {
  const auto* formal = symbol.as_if<slang::ast::FormalArgumentSymbol>();
  return formal != nullptr && hir::BindsByReference(ParamDirectionOf(*formal));
}

}  // namespace

template <typename PartsOf, typename DeclaredBy>
auto UnitLowerer::StaticPrefixesWith(
    const std::vector<AccessedPart>& accesses, const WalkFrame& frame,
    PartsOf parts_of, DeclaredBy declared_by)
    -> diag::Result<std::vector<hir::StaticPrefix>> {
  std::vector<hir::StaticPrefix> out;
  out.reserve(accesses.size());
  // The static prefixes `out` holds, so that a name a view defines adds one
  // only where it is not there already.
  std::set<hir::StaticPrefix> held;
  const auto append = [&](hir::StaticPrefix static_prefix) {
    held.insert(static_prefix);
    out.push_back(std::move(static_prefix));
  };
  // The part `named` names of a cell whose value is what its select's name
  // reaches, settled for the object being lowered.
  const auto part_of =
      [&](const NamedPart& named,
          bool bound_by_a_call) -> diag::Result<hir::PrefixPart> {
    return std::visit(
        Overloaded{
            [](const hir::WholeCell& whole) -> diag::Result<hir::PrefixPart> {
              return whole;
            },
            [&](const NamedSelect& select) -> diag::Result<hir::PrefixPart> {
              ReadTypeDefinitions();
              auto positions = PartPositionsOf(
                  *this, frame, *select.written, select.lowered,
                  bound_by_a_call, select.watched_for);
              if (!positions) {
                return std::unexpected(std::move(positions.error()));
              }
              return hir::PrefixSelect{
                  .prefix = select.lowered,
                  .place = base::ComponentIndex{0},
                  .positions = *std::move(positions)};
            }},
        named);
  };
  // The part was read off the symbol the analyzed text names, and what is
  // stated is the storage that name reaches, which for a name through a port
  // or a view may be of another type. Where that storage has no statable
  // parts, the whole of it is stated.
  const auto observe =
      [&](const AccessedPart& access, const hir::PrefixCell& cell,
          const slang::ast::Type& reached_type) -> diag::Result<void> {
    switch (PartAddressingOf(reached_type)) {
      case PartAddressing::kWholeOnly:
        append(hir::StaticPrefix{.cell = cell, .part = hir::WholeCell{}});
        return {};
      case PartAddressing::kBits:
      case PartAddressing::kSelects:
        break;
    }
    auto parts = parts_of(access);
    if (!parts) return std::unexpected(std::move(parts.error()));
    for (const NamedPart& part : *parts) {
      auto named = part_of(part, false);
      if (!named) return std::unexpected(std::move(named.error()));
      append(hir::StaticPrefix{.cell = cell, .part = *std::move(named)});
    }
    return {};
  };
  for (const auto& access : accesses) {
    // Nothing writes these while a wait stands, so none is watched: a foreach
    // loop variable is read-only (LRM 12.7.3), an array method's iterator
    // exists only inside its method's expression (LRM 7.12), and a pattern's
    // binding is set by the match (LRM 12.6), the front end refusing any other
    // write to it.
    if (access.symbol->kind == slang::ast::SymbolKind::Iterator ||
        access.symbol->kind == slang::ast::SymbolKind::PatternVar) {
      continue;
    }

    // A variable the reading body declares is watched as that declaration,
    // the lexical binding winning as it does for a name read (LRM 6.21). A
    // `ref` formal's storage is its actual (LRM 13.5.2), which may lie inside
    // a value no write states the parts of, so a wait on one compares the
    // value of what it reads itself: each part is stated by the name the text
    // reads it by, a read of all of it by the first name that reaches it, and
    // the wait finds it inside whatever the actual names.
    if (const std::optional<hir::ProceduralVarId> var =
            declared_by(*access.symbol)) {
      AccessedPart named = access;
      if (std::holds_alternative<WholePart>(access.part) &&
          !access.reached_by.empty()) {
        named.part = SelectedParts{.prefixes = {access.reached_by.front()}};
      }
      auto parts = parts_of(named);
      if (!parts) return std::unexpected(std::move(parts.error()));
      const bool bound_by_a_call = IsBoundByACall(*access.symbol);
      for (const NamedPart& part : *parts) {
        auto named_part = part_of(part, bound_by_a_call);
        if (!named_part) return std::unexpected(std::move(named_part.error()));
        append(
            hir::StaticPrefix{
                .cell = hir::ProceduralVarRef{.var = *var},
                .part = *std::move(named_part)});
      }
      continue;
    }

    const source::Span span =
        access.reached_by.empty()
            ? frontend::PointSpanOf(access.symbol->location)
            : frontend::SpanOf(access.reached_by.front()->sourceRange);
    auto resolved =
        ResolveReferent(*access.symbol, frame, frame.InternSpan(span));
    if (!resolved) return std::unexpected(std::move(resolved.error()));
    const slang::ast::ValueSymbol& target = *resolved->symbol;
    const auto observe_cell =
        [&](const hir::ValueTarget& cell) -> diag::Result<void> {
      return observe(access, cell, target.getType());
    };

    switch (resolved->kind) {
      // A name a view defined for itself stands for an expression of the
      // interface's (LRM 25.5.4), which may join several declarations or
      // compute a value, so it is no declaration of its own to wait on. Each
      // name that reached it is watched from where that name started, the way
      // a variable read is below, at every member the interface published it
      // as a change to.
      case Referent::kViewDefinedName: {
        const auto& offered = target.as<slang::ast::ModportPortSymbol>();
        // A name designating storage is read and written as the places it
        // stands for, each at the bits a use reaches (LRM 11.5.3), so a write
        // taking some bits of a place out of a list leaves the rest of that
        // place on it (LRM 9.2.2.2.1 b). A use of the whole name is its own
        // prefix. Each prefix is stated once and watched at every place it
        // reaches; a reader taking only whole cells watches each member whole.
        AccessedPart named = access;
        if (std::holds_alternative<WholePart>(access.part)) {
          named.part = SelectedParts{.prefixes = access.reached_by};
        }
        std::optional<std::vector<NamedPart>> stated;
        bool prefixes_watched = false;
        const auto append_new = [&](const hir::StaticPrefix& static_prefix) {
          if (!held.contains(static_prefix)) append(static_prefix);
        };
        for (RouteOrigin& origin : StartsOfNames(frame, access.reached_by)) {
          auto observed =
              ObservedThroughModport(offered, frame, std::move(origin), span);
          if (!observed) return std::unexpected(std::move(observed.error()));
          const auto* meaning =
              std::get_if<hir::ViewDefinedPlace>(observed->meaning);
          if (meaning == nullptr) {
            std::ranges::for_each(observed->members, append_new);
            continue;
          }
          if (!stated.has_value()) {
            auto asked = parts_of(named);
            if (!asked) return std::unexpected(std::move(asked.error()));
            stated = *std::move(asked);
          }
          for (const NamedPart& part : *stated) {
            const auto* select = std::get_if<NamedSelect>(&part);
            if (select == nullptr) {
              std::ranges::for_each(observed->members, append_new);
              continue;
            }
            if (prefixes_watched) continue;
            const hir::ViewPlaceRoute& route =
                ViewPlaceRouteOf(frame, select->lowered);
            ReadTypeDefinitions();
            for (std::uint32_t place = 0; place < route.parts.size(); ++place) {
              auto positions = ViewPlacePositionsOf(
                  *this, frame,
                  unit_.scope_classes.Signature(route.scope_class), *meaning,
                  place, *select->written, select->lowered,
                  select->watched_for);
              if (!positions) {
                return std::unexpected(std::move(positions.error()));
              }
              append_new(
                  hir::StaticPrefix{
                      .cell = hir::ValueTarget{route.parts[place]},
                      .part = hir::PrefixSelect{
                          .prefix = select->lowered,
                          .place = base::ComponentIndex{place},
                          .positions = *std::move(positions)}});
            }
          }
          prefixes_watched = true;
        }
        break;
      }
      // A value fixed before simulation starts never changes, so a read of one
      // subscribes to nothing: a parameter, a specparam or an enumeration name
      // (LRM 6.20.2, 6.20.5, 6.19).
      case Referent::kParameterConstant:
      case Referent::kEnumConstant:
        break;
      case Referent::kPatternBinding:
        throw InternalError(
            "StaticPrefixesWith: a pattern's binding is never watched, and is "
            "passed over before its referent is resolved");
      // LRM 9.2.2.2.1 excludes a reference to a class object, which a handle to
      // the invoking object is.
      case Referent::kThisHandle:
        break;
      // A static property is the one copy its class shares and is usable with
      // no object of that type (LRM 8.9), so it is a variable read within the
      // block like any other. An instance property is reached through an
      // object, which the clause above excludes.
      case Referent::kClassProperty: {
        const auto& prop = target.as<slang::ast::ClassPropertySymbol>();
        if (prop.lifetime != slang::ast::VariableLifetime::Static) break;
        // A covergroup's options are the coverage library's (LRM 19.7), held
        // where no wait watches.
        if (IsCovergroupMember(prop)) {
          return diag::Fail(
              frame.InternSpan(span), diag::DiagCode::kUnsupportedClassFeature,
              "watching a covergroup's options for a change is not yet "
              "supported");
        }
        auto property = ResolveStaticPropertyTarget(frame, prop, span);
        if (!property) return std::unexpected(std::move(property.error()));
        if (auto observed = observe_cell(*property); !observed) {
          return std::unexpected(std::move(observed.error()));
        }
        break;
      }
      // The same text watches, in each instance, what that instance's own names
      // reach. A name through an interface port reaches whatever the port is
      // bound to (LRM 25.3), so such a read is watched through the port; a name
      // leaving the instance reaches whatever stands where it lands (LRM
      // 23.8), so such a read is watched from there; any other name reaches the
      // same storage in every instance, which is where the symbol sits.
      case Referent::kVariableStorage:
      case Referent::kNetStorage: {
        auto cells = CellsReachedBy(frame, target, access.reached_by, span);
        if (!cells) return std::unexpected(std::move(cells.error()));
        for (const hir::ValueTarget& cell : *cells) {
          if (auto observed = observe_cell(cell); !observed) {
            return std::unexpected(std::move(observed.error()));
          }
        }
        break;
      }
      // An output clockvar names no value (LRM 14.3): nothing waits for one,
      // and what a drive of it writes is the signal behind it, at its block's
      // event (LRM 14.16) rather than where the drive stands.
      case Referent::kClockingOutput:
        break;
      case Referent::kPrimitivePort:
      case Referent::kAssertionLocal:
      case Referent::kStructureMember:
      case Referent::kNotAValue:
        throw InternalError(
            "StaticPrefixesWith: an access resolved to a declaration that "
            "holds nothing a wait watches -- please report this as a bug");
    }
  }

  return out;
}

namespace {

// The parts of a bit vector `access` reaches: the whole of it, or the part
// each select names, as `select_of` names it.
template <typename SelectOf>
auto StatedPartsOf(const AccessedPart& access, SelectOf select_of)
    -> diag::Result<std::vector<NamedPart>> {
  return std::visit(
      Overloaded{
          [](const WholePart&) -> diag::Result<std::vector<NamedPart>> {
            return std::vector<NamedPart>{hir::WholeCell{}};
          },
          [&](const SelectedParts& named)
              -> diag::Result<std::vector<NamedPart>> {
            std::vector<NamedPart> parts;
            parts.reserve(named.prefixes.size());
            for (const slang::ast::Expression* prefix : named.prefixes) {
              diag::Result<NamedSelect> select = select_of(*prefix);
              if (!select) {
                return std::unexpected(std::move(select.error()));
              }
              parts.emplace_back(*select);
            }
            return parts;
          }},
      access.part);
}

}  // namespace

auto UnitLowerer::StaticPrefixesOf(
    ExprLowerer& lowerer, const std::vector<AccessedPart>& accesses,
    const WalkFrame& frame) -> diag::Result<std::vector<hir::StaticPrefix>> {
  return StaticPrefixesWith(
      accesses, frame,
      [&](const AccessedPart& access) {
        return StatedPartsOf(
            access,
            [&](const slang::ast::Expression& prefix)
                -> diag::Result<NamedSelect> {
              auto lowered = lowerer.LowerExpr(prefix, frame);
              if (!lowered) return std::unexpected(std::move(lowered.error()));
              return NamedSelect{
                  .written = &prefix,
                  .lowered = frame.Exprs().Add(*std::move(lowered)),
                  .watched_for = support::EventEdge::kAnyChange};
            });
      },
      [&](const slang::ast::ValueSymbol& symbol) {
        return lowerer.LookupProceduralVar(symbol);
      });
}

auto UnitLowerer::StaticPrefixesOf(
    ExprLowerer& lowerer, const std::vector<AccessedPart>& accesses,
    const WalkFrame& frame, const slang::ast::Expression& operand,
    hir::ExprId signal, support::EventEdge edge)
    -> diag::Result<std::vector<hir::StaticPrefix>> {
  return StaticPrefixesWith(
      accesses, frame,
      [&](const AccessedPart& access) {
        return StatedPartsOf(
            access,
            [&](const slang::ast::Expression& prefix)
                -> diag::Result<NamedSelect> {
              if (&prefix == &operand) {
                return NamedSelect{
                    .written = &prefix, .lowered = signal, .watched_for = edge};
              }
              auto lowered = lowerer.LowerExpr(prefix, frame);
              if (!lowered) return std::unexpected(std::move(lowered.error()));
              return NamedSelect{
                  .written = &prefix,
                  .lowered = frame.Exprs().Add(*std::move(lowered)),
                  .watched_for = support::EventEdge::kAnyChange};
            });
      },
      [&](const slang::ast::ValueSymbol& symbol) {
        return lowerer.LookupProceduralVar(symbol);
      });
}

auto UnitLowerer::CellsReachedBy(
    const WalkFrame& frame, const slang::ast::ValueSymbol& target,
    std::span<const slang::ast::Expression* const> names, source::Span span)
    -> diag::Result<std::vector<hir::ValueTarget>> {
  std::vector<hir::ValueTarget> cells;
  std::set<hir::ValueTarget> listed;
  for (RouteOrigin& origin : StartsOfNames(frame, names)) {
    auto cell = ResolveValueTarget(frame, target, std::move(origin), span);
    if (!cell) return std::unexpected(std::move(cell.error()));
    if (listed.insert(*cell).second) cells.push_back(*cell);
  }
  return cells;
}

}  // namespace lyra::lowering::ast_to_hir

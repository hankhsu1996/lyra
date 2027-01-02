#include "lyra/lowering/ast_to_hir/climb.hpp"

#include <algorithm>
#include <cstddef>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/ast/types/Type.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/lowering/ast_to_hir/canonical_body.hpp"
#include "lyra/lowering/ast_to_hir/connected_interface.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// The body of the instance `scope` stands in, or nothing above the top.
auto InstanceBodyAround(const slang::ast::Scope* scope)
    -> const slang::ast::InstanceBodySymbol* {
  for (const slang::ast::Scope* at = scope; at != nullptr;
       at = at->asSymbol().getHierarchicalParent()) {
    if (const auto* body =
            at->asSymbol().as_if<slang::ast::InstanceBodySymbol>()) {
      return body;
    }
  }
  return nullptr;
}

// Whether `scope` is `above` or stands somewhere below it.
auto StandsIn(const slang::ast::Scope& scope, const slang::ast::Scope& above)
    -> bool {
  for (const slang::ast::Scope* at = &scope; at != nullptr;
       at = at->asSymbol().getHierarchicalParent()) {
    if (at == &above) return true;
  }
  return false;
}

// The body of the instance enclosing `body`, or nothing at the top.
auto EnclosingBody(const slang::ast::InstanceBodySymbol& body)
    -> const slang::ast::InstanceBodySymbol* {
  const slang::ast::InstanceSymbol* instance = body.parentInstance;
  return instance == nullptr ? nullptr
                             : InstanceBodyAround(instance->getParentScope());
}

// Whether `scope` is `reader` or a scope inside it, as opposed to one of
// another instance. An instance's body is where one instance ends, so the walk
// stops at the first it meets.
auto Within(
    const slang::ast::Scope& scope,
    const slang::ast::InstanceBodySymbol& reader) -> bool {
  for (const slang::ast::Scope* at = &scope; at != nullptr;
       at = at->asSymbol().getHierarchicalParent()) {
    const slang::ast::Symbol& symbol = at->asSymbol();
    if (&symbol == &reader) return true;
    if (symbol.kind == slang::ast::SymbolKind::InstanceBody) return false;
  }
  return false;
}

// Whether `body` is `reader` or the body of an instance `reader` stands in.
auto Encloses(
    const slang::ast::InstanceBodySymbol& body,
    const slang::ast::InstanceBodySymbol& reader) -> bool {
  for (const slang::ast::InstanceBodySymbol* at = &reader; at != nullptr;
       at = EnclosingBody(*at)) {
    if (at == &body) return true;
  }
  return false;
}

// The scopes the classes a name passes through belong to (LRM 6.22): the class
// of each value it holds a handle of, and the class each member it names is
// declared in. A name written plainly passes through only what it found.
auto ClassScopesAlong(
    const slang::ast::Symbol& found,
    const slang::ast::HierarchicalReference& written)
    -> std::vector<const slang::ast::Scope*> {
  std::vector<const slang::ast::Scope*> scopes;
  const auto note = [&](const slang::ast::ClassType& cls) {
    const slang::ast::Scope* scope = &ReplicatingScope(cls);
    if (std::ranges::find(scopes, scope) == scopes.end()) {
      scopes.push_back(scope);
    }
  };
  const auto note_classes_of = [&](const slang::ast::Symbol& symbol) {
    if (const auto* value = symbol.as_if<slang::ast::ValueSymbol>()) {
      if (const auto* cls = value->getType()
                                .getCanonicalType()
                                .as_if<slang::ast::ClassType>()) {
        note(*cls);
      }
    }
    if (const slang::ast::Scope* owner = symbol.getParentScope()) {
      if (const auto* cls = owner->asSymbol().as_if<slang::ast::ClassType>()) {
        note(*cls);
      }
    }
  };
  if (written.path.empty()) note_classes_of(found);
  for (const auto& element : written.path) {
    note_classes_of(*element.symbol);
  }
  return scopes;
}

// The scope enclosing `reader` that the upward search found `head` in, or
// nothing where `head` is the reader's own.
auto FoundAbove(
    const slang::ast::Symbol& head,
    const slang::ast::InstanceBodySymbol& reader) -> const slang::ast::Scope* {
  const slang::ast::Scope* found_in = head.getHierarchicalParent();
  if (found_in == nullptr || Within(*found_in, reader)) return nullptr;
  const slang::ast::SymbolKind kind = found_in->asSymbol().kind;
  if (kind != slang::ast::SymbolKind::InstanceBody &&
      kind != slang::ast::SymbolKind::GenerateBlock) {
    return nullptr;
  }
  return found_in;
}

}  // namespace

auto LandingScope(
    const slang::ast::Symbol& found,
    const slang::ast::HierarchicalReference& written,
    const slang::ast::InstanceBodySymbol& reader) -> const slang::ast::Scope* {
  if (written.isViaIfacePort()) return nullptr;
  if (written.path.empty()) return FoundAbove(found, reader);
  const slang::ast::Symbol& head = *written.path.front().symbol;
  // The upward search matches only a scope or an instance (LRM 23.8); a name
  // that starts at a value -- a virtual interface, a class handle -- reaches
  // through whatever that value holds and climbs nowhere.
  if (head.kind != slang::ast::SymbolKind::Root &&
      head.kind != slang::ast::SymbolKind::Instance &&
      head.kind != slang::ast::SymbolKind::InstanceArray && !head.isScope()) {
    return nullptr;
  }

  // A path written from `$root` starts at the top-level instance it names
  // next (LRM 23.6).
  if (head.kind == slang::ast::SymbolKind::Root) {
    if (written.path.size() < 2) return nullptr;
    const auto* top =
        written.path[1].symbol->as_if<slang::ast::InstanceSymbol>();
    if (top == nullptr || &top->body == &reader) return nullptr;
    return &top->body;
  }

  // The search matched the definition name of an instance the reader stands
  // in, or the name of a top-level instance, and continues from that instance
  // (LRM 23.8).
  if (const auto* instance = head.as_if<slang::ast::InstanceSymbol>()) {
    const slang::ast::Scope* holder = instance->getParentScope();
    const bool top_level =
        holder != nullptr &&
        holder->asSymbol().kind == slang::ast::SymbolKind::Root;
    if (top_level || Encloses(instance->body, reader)) {
      if (&instance->body == &reader) return nullptr;
      return &instance->body;
    }
  }

  // The search found the name in a scope enclosing the reader's instance,
  // and continues from that scope.
  return FoundAbove(head, reader);
}

auto ClimbOutOf(
    const slang::ast::Symbol& found,
    const slang::ast::HierarchicalReference& written,
    const slang::ast::InstanceBodySymbol& reader)
    -> std::optional<ClimbAnchor> {
  const slang::ast::Scope* landed = LandingScope(found, written, reader);
  if (landed == nullptr) return std::nullopt;
  const slang::ast::InstanceBodySymbol* instance = InstanceBodyAround(landed);
  if (instance == nullptr) {
    throw InternalError(
        "ClimbOutOf: a name lands in an instance's body or a generate block "
        "inside one");
  }
  std::vector<const slang::ast::Scope*> blocks_passed;
  const slang::ast::Scope* run = nullptr;
  for (const auto& element : written.path) {
    if (element.symbol->kind == slang::ast::SymbolKind::GenerateBlockArray) {
      continue;
    }
    if (const auto* block =
            element.symbol->as_if<slang::ast::GenerateBlockSymbol>()) {
      run = block;
      continue;
    }
    if (run != nullptr) blocks_passed.push_back(std::exchange(run, nullptr));
  }
  if (run != nullptr) blocks_passed.push_back(run);
  return ClimbAnchor{
      .scope = landed,
      .blocks_passed = std::move(blocks_passed),
      .instance = instance,
      .carries = ClassScopesAlong(found, written)};
}

auto CarriedLandingsOf(std::span<const ClimbAnchor> landings)
    -> CarriedLandings {
  CarriedLandings carried;
  for (const ClimbAnchor& landing : landings) {
    for (const slang::ast::Scope* scope : landing.carries) {
      carried.try_emplace(scope, landing.scope);
    }
  }
  return carried;
}

ReaderPaths::ReaderPaths(
    const slang::ast::InstanceBodySymbol& reader, CarriedLandings carried)
    : reader_(&reader),
      carried_(std::move(carried)),
      paths_{{&reader, ThroughMembers{}}},
      to_visit_{&reader} {
}

void ReaderPaths::Reach(
    const slang::ast::InstanceBodySymbol& from, ReachStep step) {
  const slang::ast::Scope* onto =
      std::visit([](const auto& passed) { return passed.onto; }, step);
  if (paths_.contains(onto)) return;
  ThroughMembers path = paths_.at(&from);
  path.push_back(step);
  paths_.emplace(onto, std::move(path));
}

void ReaderPaths::VisitNext() {
  const slang::ast::Scope& scope = *to_visit_.front();
  to_visit_.pop_front();
  // A generate block is bound to nothing and handed nothing of its own.
  const auto* body = scope.asSymbol().as_if<slang::ast::InstanceBodySymbol>();
  if (body == nullptr || !visited_.insert(body).second) return;
  for (const slang::ast::Symbol* member : body->getPortList()) {
    const auto* port = member->as_if<slang::ast::InterfacePortSymbol>();
    if (port == nullptr) continue;
    const ConnectedInterface bound =
        ConnectedInterfaceOf(port->getConnection());
    for (std::size_t i = 0; i < bound.instances.size(); ++i) {
      const slang::ast::Scope* onto = &bound.instances[i]->body;
      Reach(*body, PortPassed{.port = port, .position = i, .onto = onto});
      to_visit_.push_back(onto);
    }
  }
  const std::vector<HandedScope> handed =
      ScopesHandedTo(InstantiationOf(*body));
  for (std::size_t i = 0; i < handed.size(); ++i) {
    const slang::ast::Scope* onto = handed[i].scope;
    if (!StandInOneDesign(InstanceHolding(*onto), InstantiationOf(*body))) {
      continue;
    }
    Reach(*body, HandedScopePassed{.position = i, .onto = onto});
    if (handed[i].leads_on) to_visit_.push_back(onto);
  }
}

auto ReaderPaths::To(const slang::ast::Scope& target)
    -> std::optional<ReachPath> {
  if (!StandInOneDesign(InstanceHolding(target), InstantiationOf(*reader_))) {
    return std::nullopt;
  }
  if (StandsIn(target, *reader_)) return ThroughMembers{};
  while (!paths_.contains(&target) && !to_visit_.empty()) VisitNext();
  for (const slang::ast::Scope* around = &target; around != nullptr;
       around = around->asSymbol().getHierarchicalParent()) {
    if (const auto found = paths_.find(around); found != paths_.end()) {
      return found->second;
    }
  }
  if (const auto landing = carried_.find(&target); landing != carried_.end()) {
    return FromLanding{.scope = landing->second};
  }
  return std::nullopt;
}

}  // namespace lyra::lowering::ast_to_hir

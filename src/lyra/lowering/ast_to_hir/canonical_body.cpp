#include "lyra/lowering/ast_to_hir/canonical_body.hpp"

#include <algorithm>
#include <format>
#include <ranges>
#include <string>
#include <vector>

#include <slang/ast/Compilation.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/InstanceSymbols.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// Where a member sits in its scope: the index the front end gave it, which
// numbers members in order but with room left for what elaboration inserts,
// so it is matched and never counted along; and its kind, since an implicit
// net shares the index of the member it was declared for.
struct MemberSite {
  slang::ast::SymbolIndex index;
  slang::ast::SymbolKind kind;
};

// The scope `symbol` is read as, on the way down a hierarchy: an instance as
// its body, and any other scope as itself.
auto ScopeOf(const slang::ast::Symbol& symbol) -> const slang::ast::Scope& {
  if (const auto* instance = symbol.as_if<slang::ast::InstanceSymbol>()) {
    return instance->body;
  }
  return symbol.as<slang::ast::Scope>();
}

}  // namespace

auto CounterpartUnder(
    const slang::ast::InstanceSymbol& inst,
    const slang::ast::InstanceBodySymbol& under,
    const slang::ast::InstanceBodySymbol& body)
    -> const slang::ast::InstanceSymbol& {
  // A body is a member of nothing: the front end parents it to the scope
  // declaring its definition, and its place in the hierarchy is its instance's.
  // The site of each member on the way down is matched -- an instance in its
  // scope, a generate block in its body or its loop, an element in its array.
  std::vector<MemberSite> sites;
  for (const slang::ast::Symbol* at = &inst; at != &under;) {
    if (const auto* enclosing = at->as_if<slang::ast::InstanceBodySymbol>()) {
      at = &InstantiationOf(*enclosing);
      continue;
    }
    sites.push_back(MemberSite{.index = at->getIndex(), .kind = at->kind});
    at = &at->getParentScope()->asSymbol();
  }
  const slang::ast::Symbol* found = &body;
  for (const MemberSite& site : std::views::reverse(sites)) {
    const CountedMembers members = MembersOf(ScopeOf(*found));
    const auto member =
        std::ranges::find_if(members, [&](const slang::ast::Symbol& candidate) {
          return candidate.getIndex() == site.index &&
                 candidate.kind == site.kind;
        });
    if (member == members.end()) {
      throw InternalError(
          std::format(
              "CounterpartUnder: '{}' stands under a body elaborated alike "
              "with '{}', which has no member at the same site",
              inst.getHierarchicalPath(),
              InstantiationOf(body).getHierarchicalPath()));
    }
    found = &*member;
  }
  return found->as<slang::ast::InstanceSymbol>();
}

namespace {

// The nearest instance above `inst` in the hierarchy that the front end left
// pointing at another's body, or null where none is.
auto PointedAtInstanceAbove(const slang::ast::InstanceSymbol& inst)
    -> const slang::ast::InstanceSymbol* {
  for (const slang::ast::Scope* level = inst.getParentScope(); level != nullptr;
       level = level->asSymbol().getHierarchicalParent()) {
    const auto* body =
        level->asSymbol().as_if<slang::ast::InstanceBodySymbol>();
    if (body == nullptr) continue;
    if (body->parentInstance != nullptr &&
        body->parentInstance->getCanonicalBody() != nullptr) {
      return body->parentInstance;
    }
  }
  return nullptr;
}

}  // namespace

auto CanonicalBodyOf(const slang::ast::InstanceSymbol& inst)
    -> const slang::ast::InstanceBodySymbol& {
  if (const slang::ast::InstanceBodySymbol* shared = inst.getCanonicalBody()) {
    return *shared;
  }
  // The front end elaborated the body of an instance it left pointing at
  // another's only because a name reached into it, marking nothing below it as
  // shared, so what stands below is read where its counterpart stands.
  if (const slang::ast::InstanceSymbol* above = PointedAtInstanceAbove(inst)) {
    return CanonicalBodyOf(
        CounterpartUnder(inst, above->body, *above->getCanonicalBody()));
  }
  return inst.body;
}

auto CanonicalInstanceOf(const slang::ast::InstanceSymbol& inst)
    -> const slang::ast::InstanceSymbol& {
  return InstantiationOf(CanonicalBodyOf(inst));
}

auto VirtualInterfaceInstanceOf(const slang::ast::InstanceSymbol& inst)
    -> const slang::ast::InstanceSymbol* {
  for (const slang::ast::InstanceBodySymbol* body = &inst.body; body != nullptr;
       body =
           InstantiationOf(*body).getParentScope()->getContainingInstance()) {
    if (body->flags.has(slang::ast::InstanceFlags::Virtual)) {
      return &InstantiationOf(*body);
    }
  }
  return nullptr;
}

auto StandInOneDesign(
    const slang::ast::InstanceSymbol& a, const slang::ast::InstanceSymbol& b)
    -> bool {
  return VirtualInterfaceInstanceOf(a) == VirtualInterfaceInstanceOf(b);
}

auto ElaboratedAsDeclared(const slang::ast::InstanceBodySymbol& iface) -> bool {
  return iface.hierarchyOverrideNode == nullptr &&
         !iface.getCompilation().hasInstanceChangedByConfig(iface);
}

auto LoweringNameOf(
    const slang::ast::InstanceSymbol& inst, const GenerateConstructs& generates)
    -> std::string {
  const slang::ast::InstanceSymbol& lowered_for = CanonicalInstanceOf(inst);
  // A virtual interface instance stands nowhere in the hierarchy, whatever
  // path it was given, and is the interface under the type's parameters (LRM
  // 25.9). A space is in no identifier (LRM 5.6.1), so no path is spelt alike.
  const slang::ast::InstanceSymbol* virtual_instance =
      VirtualInterfaceInstanceOf(lowered_for);
  if (virtual_instance == nullptr) return lowered_for.getHierarchicalPath();
  std::string below = lowered_for.getHierarchicalPath();
  below.erase(0, virtual_instance->getHierarchicalPath().size());
  return "virtual " +
         InterfaceIdentity(*virtual_instance, PathNames(generates)) + below;
}

}  // namespace lyra::lowering::ast_to_hir

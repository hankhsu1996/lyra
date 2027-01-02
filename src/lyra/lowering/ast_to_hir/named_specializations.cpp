#include "lyra/lowering/ast_to_hir/named_specializations.hpp"

#include <set>
#include <span>
#include <unordered_map>
#include <utility>
#include <vector>

#include <slang/ast/Compilation.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>

#include "lyra/lowering/ast_to_hir/unit_identity.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// The innermost class or scope of the design hierarchy `scope` is or stands
// in, or nothing for a scope of a namespace outside every class.
auto HolderOf(const slang::ast::Scope& scope) -> const slang::ast::Scope* {
  for (const slang::ast::Scope* level = &scope; level != nullptr;
       level = level->asSymbol().getParentScope()) {
    if (level->asSymbol().kind == slang::ast::SymbolKind::ClassType ||
        IsInstanceScope(*level)) {
      return level;
    }
  }
  return nullptr;
}

// What `named` holds for `scope`, none where it holds nothing for it.
auto SpecializationsFor(
    const std::unordered_map<
        const slang::ast::Scope*, std::vector<const slang::ast::ClassType*>>&
        named,
    const slang::ast::Scope& scope)
    -> std::span<const slang::ast::ClassType* const> {
  const auto found = named.find(&scope);
  if (found == named.end()) return {};
  return found->second;
}

}  // namespace

NamedSpecializations::NamedSpecializations(
    const slang::ast::Compilation& front_end) {
  std::set<std::pair<const slang::ast::Scope*, const slang::ast::ClassType*>>
      in_holder;
  for (const auto& named : front_end.getNamedSpecializations()) {
    const slang::ast::ClassType* cls = named.type;
    const slang::ast::Scope* holder = HolderOf(*named.scope);
    if (holder == nullptr || !in_holder.emplace(holder, cls).second ||
        InstancesOf(*cls).empty()) {
      continue;
    }
    by_holder_[holder].push_back(cls);
    if (const slang::ast::InstanceBodySymbol* body =
            holder->getContainingInstance()) {
      by_body_[body].push_back(cls);
    }
  }
}

auto NamedSpecializations::In(const slang::ast::Scope& holder) const
    -> std::span<const slang::ast::ClassType* const> {
  return SpecializationsFor(by_holder_, holder);
}

auto NamedSpecializations::InBodyOf(const slang::ast::InstanceBodySymbol& body)
    const -> std::span<const slang::ast::ClassType* const> {
  return SpecializationsFor(by_body_, body);
}

}  // namespace lyra::lowering::ast_to_hir

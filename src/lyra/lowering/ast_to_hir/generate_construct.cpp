#include "lyra/lowering/ast_to_hir/generate_construct.hpp"

#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <unordered_map>

#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/BlockSymbols.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"

namespace lyra::lowering::ast_to_hir {

auto GenerateConstructs::ListingOf(const slang::ast::Scope& scope) const
    -> const Listing& {
  const auto [found, inserted] = listings_.try_emplace(&scope);
  Listing& listing = found->second;
  if (!inserted) return listing;
  std::unordered_map<std::string, std::uint32_t> written_before;
  for (const slang::ast::Symbol& member : MembersOf(scope)) {
    const std::optional<std::string> label = ExternalNameOfGenerate(member);
    if (!label.has_value()) continue;
    listing.disambiguators.emplace(&member, written_before[*label]++);
    if (const auto* block = member.as_if<slang::ast::GenerateBlockSymbol>()) {
      listing.constructs[block->constructIndex].push_back(block);
    }
  }
  return listing;
}

auto GenerateConstructs::AlternativesOf(
    const slang::ast::GenerateBlockSymbol& block) const
    -> std::span<const slang::ast::GenerateBlockSymbol* const> {
  const slang::ast::Scope* scope = block.getParentScope();
  if (scope == nullptr) {
    throw InternalError(
        "GenerateConstructs::AlternativesOf: a generate block stands in no "
        "scope");
  }
  return ListingOf(*scope).constructs.at(block.constructIndex);
}

auto GenerateConstructs::OpensItsConstruct(
    const slang::ast::GenerateBlockSymbol& block) const -> bool {
  return AlternativesOf(block).front() == &block;
}

auto GenerateConstructs::LabelDisambiguatorOf(
    const slang::ast::GenerateBlockSymbol& block) const -> std::uint32_t {
  const slang::ast::Symbol* written = &block;
  if (block.getArrayIndex() != nullptr) {
    const slang::ast::Scope* loop = block.getParentScope();
    if (loop == nullptr) return 0;
    written = &loop->asSymbol();
  }
  const slang::ast::Scope* scope = written->getParentScope();
  if (scope == nullptr) return 0;
  const auto& disambiguators = ListingOf(*scope).disambiguators;
  const auto found = disambiguators.find(written);
  if (found == disambiguators.end()) {
    throw InternalError(
        "GenerateConstructs::LabelDisambiguatorOf: a generate block is a "
        "member of the scope holding it");
  }
  return found->second;
}

}  // namespace lyra::lowering::ast_to_hir

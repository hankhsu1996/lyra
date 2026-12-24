#include "lyra/runtime/name_lookup.hpp"

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string_view>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/hash.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/hierarchical_name.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::runtime {

namespace {

// The alternatives of a conditional generate may share a name (LRM 27.5), and
// the first stands for them, since which one was built is asked of the scope.
auto NamedDeclarationsOf(const abi::ScopeDeclarations& records)
    -> std::vector<NamedDeclaration> {
  std::vector<NamedDeclaration> declarations;
  declarations.reserve(
      records.elaborated.size + records.lexical.size +
      records.data_objects.size + records.type_parameters.size);
  for (const abi::ElaboratedScopeRecord* scope : records.elaborated.Entries()) {
    declarations.emplace_back(scope);
  }
  for (const abi::LexicalScopeRecord* scope : records.lexical.Entries()) {
    if (scope->Named()) declarations.emplace_back(scope);
  }
  for (std::uint32_t row = 0; row < records.data_objects.size; ++row) {
    declarations.emplace_back(DataObjectRow{row});
  }
  for (std::uint32_t row = 0; row < records.type_parameters.size; ++row) {
    declarations.emplace_back(TypeParameterRow{row});
  }
  return declarations;
}

// What answers the identifier of the member at a position of `typespec`.
auto MemberIdentifiersOf(const abi::Typespec& typespec) {
  return [members = typespec.members.Entries()](
             std::uint32_t position) -> std::string_view {
    return members[position]->identifier;
  };
}

}  // namespace

NameLookup::NameLookup(
    std::span<const abi::ScopeDeclarations* const> namespaces) {
  for (const abi::ScopeDeclarations* declared : namespaces) {
    if (support::IsCompilationUnit(declared->definition->Kind())) continue;
    packages_.try_emplace(IdentifierOf(declared->definition->name), declared);
  }
}

auto NameLookup::DeclaredName::Hash::operator()(const DeclaredName& name) const
    -> std::size_t {
  std::size_t seed = 0;
  base::HashField(seed, name.enclosing);
  base::HashField(seed, name.identifier);
  return seed;
}

NameLookup::DeclarationTable::DeclarationTable(
    const abi::ScopeDeclarations& records)
    : records_(&records),
      declarations_(NamedDeclarationsOf(records)),
      positions_(declarations_.size(), [this](std::uint32_t position) {
        return NameAt(position);
      }) {
}

// A scope's name is recorded as a hierarchical name writes it, and a data
// object's and a type parameter's as the bare identifier.
auto NameLookup::DeclarationTable::NameAt(std::uint32_t position) const
    -> DeclaredName {
  return std::visit(
      Overloaded{
          [](const abi::ElaboratedScopeRecord* scope) {
            return DeclaredName{
                .enclosing = nullptr, .identifier = IdentifierOf(scope->name)};
          },
          [](const abi::LexicalScopeRecord* scope) {
            return DeclaredName{
                .enclosing = scope->enclosing,
                .identifier = IdentifierOf(scope->name)};
          },
          [&](DataObjectRow row) {
            const auto* object = records_->data_objects.Entries()[row.value];
            return DeclaredName{
                .enclosing = object->enclosing,
                .identifier = object->identifier};
          },
          [&](TypeParameterRow row) {
            const auto* type = records_->type_parameters.Entries()[row.value];
            return DeclaredName{
                .enclosing = type->enclosing, .identifier = type->identifier};
          }},
      declarations_[position]);
}

auto NameLookup::DeclarationTable::Find(const DeclaredName& name) const
    -> const NamedDeclaration* {
  const std::optional<std::uint32_t> position =
      positions_.Find(name, [this](std::uint32_t at) { return NameAt(at); });
  return position.has_value() ? &declarations_[*position] : nullptr;
}

auto NameLookup::DeclarationNamed(
    const abi::ScopeDeclarations& declarations,
    const abi::LexicalScopeRecord* enclosing, std::string_view identifier)
    -> const NamedDeclaration* {
  const auto table =
      declarations_.try_emplace(&declarations, declarations).first;
  return table->second.Find({.enclosing = enclosing, .identifier = identifier});
}

auto NameLookup::MemberNamed(
    const abi::Typespec& typespec, std::string_view identifier)
    -> std::optional<std::uint32_t> {
  const auto identifiers = MemberIdentifiersOf(typespec);
  const auto positions =
      members_.try_emplace(&typespec, typespec.members.size, identifiers).first;
  return positions->second.Find(identifier, identifiers);
}

auto NameLookup::PackageNamed(std::string_view identifier) const
    -> const abi::ScopeDeclarations* {
  const auto found = packages_.find(identifier);
  return found == packages_.end() ? nullptr : found->second;
}

}  // namespace lyra::runtime

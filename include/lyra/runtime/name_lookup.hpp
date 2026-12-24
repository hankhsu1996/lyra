#pragma once

// What a name that reaches the run from outside the design declares where it is
// looked for. A scope is a name space in which an identifier declares at most
// one thing (LRM 23.6), and what it declares is the same in every instance of a
// class, so a class, a structure's type and the packages are each a table from
// an identifier to the one thing it declares, and finding a name costs the name
// rather than the names beside it. Which scopes a scope built is a fact of that
// scope and is asked of it.
//
// A table is made whole, and no earlier than the first name a run asks for,
// since the records it is read from never change and most runs ask nothing by
// name.

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string_view>
#include <unordered_map>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/runtime/positions_by_name.hpp"

namespace lyra::runtime {

// The position of a data object, and of a type parameter, among those a class
// or a namespace states.
struct DataObjectRow {
  std::uint32_t value = 0;
};
struct TypeParameterRow {
  std::uint32_t value = 0;
};

// What an identifier declares: scopes the run builds, one or an array of them;
// a scope it builds nothing for; a data object; or a type parameter.
using NamedDeclaration = std::variant<
    const abi::ElaboratedScopeRecord*, const abi::LexicalScopeRecord*,
    DataObjectRow, TypeParameterRow>;

class NameLookup {
 public:
  // `namespaces` are all the packages and compilation units' scopes of the run.
  explicit NameLookup(
      std::span<const abi::ScopeDeclarations* const> namespaces);

  // What `identifier` declares directly in `enclosing` of what `declarations`
  // states, or in no block of it where `enclosing` is none: a name reaches only
  // what lies directly in the scope it is relative to, so nothing a scope the
  // source gave no name declares is reached from outside it (LRM 9.3.4). Null
  // where it declares nothing there.
  [[nodiscard]] auto DeclarationNamed(
      const abi::ScopeDeclarations& declarations,
      const abi::LexicalScopeRecord* enclosing, std::string_view identifier)
      -> const NamedDeclaration*;

  // The position of the member `identifier` declares among those of the
  // structure or the union `typespec`, none where it declares none.
  [[nodiscard]] auto MemberNamed(
      const abi::Typespec& typespec, std::string_view identifier)
      -> std::optional<std::uint32_t>;

  // The package `identifier` names, null where none is so named. A compilation
  // unit's scope answers to no name, since nothing within one is reached by
  // name (LRM 37.10 detail 6).
  [[nodiscard]] auto PackageNamed(std::string_view identifier) const
      -> const abi::ScopeDeclarations*;

 private:
  struct DeclaredName {
    const abi::LexicalScopeRecord* enclosing = nullptr;
    std::string_view identifier;

    auto operator==(const DeclaredName&) const -> bool = default;

    struct Hash {
      auto operator()(const DeclaredName& name) const -> std::size_t;
    };
  };

  // Everything `records` declares under a name, found by it.
  class DeclarationTable {
   public:
    explicit DeclarationTable(const abi::ScopeDeclarations& records);

    [[nodiscard]] auto Find(const DeclaredName& name) const
        -> const NamedDeclaration*;

   private:
    [[nodiscard]] auto NameAt(std::uint32_t position) const -> DeclaredName;

    const abi::ScopeDeclarations* records_;
    std::vector<NamedDeclaration> declarations_;
    PositionsByName<DeclaredName, DeclaredName::Hash> positions_;
  };

  std::unordered_map<const abi::ScopeDeclarations*, DeclarationTable>
      declarations_;
  std::unordered_map<const abi::Typespec*, PositionsByName<std::string_view>>
      members_;
  std::unordered_map<std::string_view, const abi::ScopeDeclarations*> packages_;
};

}  // namespace lyra::runtime

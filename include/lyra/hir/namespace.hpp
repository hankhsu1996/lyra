#pragma once

#include <compare>
#include <cstddef>
#include <functional>
#include <string>
#include <utility>
#include <vector>

#include "lyra/base/fields.hpp"
#include "lyra/base/id.hpp"
#include "lyra/base/id_range.hpp"
#include "lyra/base/indexed_arena.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/hir/keyed_registry.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/subroutine_id.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

// A namespace -- a package (LRM 26.2) or the compilation-unit scope (LRM
// 3.12.1) -- as one unit names it.
using NamespaceId = base::Id<struct NamespaceIdTag>;

// A variable a namespace keeps, at its position in the namespace's declaration.
struct NamespaceVariableIdTag {
  static constexpr bool kStableWithinBody = true;
};
using NamespaceVariableId = base::Id<NamespaceVariableIdTag>;

// A subroutine a namespace declares, at its position in the namespace's
// declaration.
struct NamespaceSubroutineIdTag {
  static constexpr bool kStableWithinBody = true;
};
using NamespaceSubroutineId = base::Id<NamespaceSubroutineIdTag>;

// The name every unit gives a namespace: the unit that is it. A namespace is
// not instantiated, so the unit and the namespace are one.
struct NamespaceKey {
  std::string unit_name;

  auto operator<=>(const NamespaceKey&) const -> std::strong_ordering = default;
  struct Hash {
    auto operator()(const NamespaceKey& key) const -> std::size_t {
      return std::hash<std::string>{}(key.unit_name);
    }
  };
};

// A variable a namespace keeps (LRM 26.2): one it declares, or a static
// variable one of its subroutines declares (LRM 6.21), a formal of a static one
// included (LRM 13.3.2), named as the namespace knows it.
struct NamespaceVariable {
  support::QualifiedName name;
  TypeId type;

  auto operator==(const NamespaceVariable&) const -> bool = default;
};

using NamespaceSubroutine = DeclaredSubroutine<NamespaceSubroutineId>;

// What a namespace declares, as every unit naming it reads it, the namespace's
// own unit included: the subroutines another unit calls on no object (LRM
// 26.3), and the variables it keeps, each at the position the namespace places
// it. It is also what the namespace publishes. Each is found by the name the
// namespace knows it as.
struct NamespaceDeclaration {
  base::IndexedArena<
      NamespaceSubroutine, NamespaceSubroutineId, ByPrototypeName>
      subroutines;
  base::IndexedArena<
      NamespaceVariable, NamespaceVariableId,
      base::ByName<support::QualifiedName>>
      variables;

  auto operator==(const NamespaceDeclaration&) const -> bool = default;
};

// Every namespace one unit names, its own among them where the unit is one,
// each under one identity and with what it declares. The identity arrives
// where a name first reaches the namespace, and what it declares is read then,
// from the namespace's signature, which is what its own unit reads too.
class NamespaceRegistry {
 public:
  explicit NamespaceRegistry(std::string unit_name)
      : entries_(std::move(unit_name)) {
  }

  // The namespace `key` names, and whether it entered just now, in which case
  // what it declares is still to be set.
  auto Enter(NamespaceKey key) -> std::pair<NamespaceId, bool> {
    return entries_.Enter(std::move(key));
  }

  void SetDeclaration(NamespaceId id, NamespaceDeclaration declaration) {
    entries_.SetContent(id, std::move(declaration));
  }

  [[nodiscard]] auto HasDeclaration(NamespaceId id) const -> bool {
    return entries_.HasContent(id);
  }

  [[nodiscard]] auto Declaration(NamespaceId id) const
      -> const NamespaceDeclaration& {
    return entries_.ContentOf(id);
  }

  // The variable at `variable` of what the namespace `owner` declares.
  [[nodiscard]] auto VariableOf(NamespaceId owner, NamespaceVariableId variable)
      const -> const NamespaceVariable& {
    return Declaration(owner).variables.Get(variable);
  }

  // The subroutine at `subroutine` of what the namespace `owner` declares.
  [[nodiscard]] auto SubroutineOf(
      NamespaceId owner, NamespaceSubroutineId subroutine) const
      -> const NamespaceSubroutine& {
    return Declaration(owner).subroutines.Get(subroutine);
  }

  [[nodiscard]] auto KeyOf(NamespaceId id) const -> const NamespaceKey& {
    return entries_.KeyOf(id);
  }

  // Whether this unit is the namespace, rather than naming another.
  [[nodiscard]] auto IsOwn(NamespaceId id) const -> bool {
    return entries_.IsOwn(id);
  }

  // What this unit is, in the order it entered: itself, or nothing.
  [[nodiscard]] auto OwnIds() const -> std::vector<NamespaceId> {
    return entries_.OwnIds();
  }

  [[nodiscard]] auto Ids() const -> base::IdRange<NamespaceId> {
    return entries_.Ids();
  }

  [[nodiscard]] auto size() const -> std::size_t {
    return entries_.size();
  }

  auto operator==(const NamespaceRegistry&) const -> bool = default;

  // A structural walk reads what equality compares.
  static constexpr std::size_t kFieldCount = 1;

 private:
  friend struct base::FieldAccess;

  KeyedRegistry<NamespaceKey, NamespaceId, NamespaceDeclaration> entries_;
};

// What a namespace unit defines of what it declares: the entry it has for
// itself, and at each position of that entry's declaration, which data object
// of its scope each variable is -- one written in the scope or in one of its
// subroutines (LRM 26.2, 6.21) -- and which subroutine of its scope each
// subroutine it declares is.
struct NamespaceDefinition {
  NamespaceId entry;
  base::Registry<StructuralDataObjectId, NamespaceVariableId> variables;
  base::Translation<NamespaceSubroutineId, StructuralSubroutineId> subroutines;

  auto operator==(const NamespaceDefinition&) const -> bool = default;
};

}  // namespace lyra::hir

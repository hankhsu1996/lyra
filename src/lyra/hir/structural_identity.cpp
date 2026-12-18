#include "lyra/hir/structural_identity.hpp"

#include <algorithm>
#include <cstdint>
#include <string_view>
#include <type_traits>
#include <unordered_map>
#include <vector>

#include "lyra/base/fields.hpp"
#include "lyra/base/id.hpp"
#include "lyra/base/structural_walk.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/keyed_registry.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/typespec.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/stable_hash/stable_hasher.hpp"

namespace lyra::hir {
namespace {

using stable_hash::Fingerprint;
using stable_hash::StableHasher;

template <typename T, typename... Kinds>
inline constexpr bool kOneOf = (std::is_same_v<T, Kinds> || ...);

// What each type and typespec of one unit comes to, worked out the first time
// the name meets it.
class TypeNames {
 public:
  explicit TypeNames(const CompilationUnit& unit) : unit_(&unit) {
  }

  [[nodiscard]] auto Unit() const -> const CompilationUnit& {
    return *unit_;
  }

  auto Of(TypeId id) -> Fingerprint;
  auto Of(TypespecId id) -> Fingerprint;

 private:
  const CompilationUnit* unit_;
  std::unordered_map<TypeId, Fingerprint> types_;
  std::unordered_map<TypespecId, Fingerprint> typespecs_;
};

class Naming {
 public:
  explicit Naming(TypeNames& names) : names_(&names) {
  }

  void AddNumber(std::uint64_t value) {
    out_.AddNumber(value);
  }
  void AddText(std::string_view text) {
    out_.AddText(text);
  }

  [[nodiscard]] auto Finish() const -> Fingerprint {
    return out_.Finish();
  }

  // A unit is read member by member, but for the pools of its types and
  // typespecs: each of those is read where the code names it, by what it is,
  // so a pool says nothing of its own.
  void Interpret(const CompilationUnit& unit) {
    base::FieldAccess::ForEach(unit, [&](const auto& member) {
      if constexpr (!kOneOf<
                        std::remove_cvref_t<decltype(member)>, TypePool,
                        TypespecPool>) {
        base::WalkStructure(*this, member);
      }
    });
  }

  // A variable a procedure declares, and one a pattern declares, is read by
  // the code through its place in the body, and nothing outside the body
  // reaches it by name (LRM 6.21, 12.6, 23.6), so the identifier it was
  // declared under is no part of what the code does. It is the code's spelling
  // all the same, which the identity reads.
  void Interpret(const ProceduralVarDecl& var) {
    ReadAllBut(var, var.name);
  }
  void Interpret(const VariablePattern& var) {
    ReadAllBut(var, var.name);
  }

  void Interpret(TypeId id) {
    out_.AddFingerprint(names_->Of(id));
  }
  void Interpret(TypespecId id) {
    out_.AddFingerprint(names_->Of(id));
  }
  void Interpret(ClassId id) {
    base::WalkStructure(*this, Unit().classes.KeyOf(id));
  }
  void Interpret(CovergroupId id) {
    base::WalkStructure(*this, Unit().covergroups.KeyOf(id));
  }
  void Interpret(ScopeClassId id) {
    base::WalkStructure(*this, Unit().scope_classes.KeyOf(id));
  }
  void Interpret(NamespaceId id) {
    base::WalkStructure(*this, Unit().namespaces.KeyOf(id));
  }

  // A declaration of another unit is read where the code names it, by its
  // key, so of a registry only what the unit declares is read here: each entry
  // by its key, then what it declares where that is settled, in the order the
  // unit named them.
  template <typename Key, typename Id, typename Content>
  void Interpret(const KeyedRegistry<Key, Id, Content>& registry) {
    const std::vector<Id> own = registry.OwnIds();
    AddNumber(own.size());
    for (const Id id : own) {
      base::WalkStructure(*this, registry.KeyOf(id));
      const bool settled = registry.HasContent(id);
      AddNumber(settled ? 1 : 0);
      if (settled) base::WalkStructure(*this, registry.ContentOf(id));
    }
  }

  void Interpret(const TypeDefinitions& definitions) {
    const auto declares = [&](const auto& entry) {
      return entry.first.unit_name == Unit().name;
    };
    AddNumber(
        static_cast<std::uint64_t>(
            std::ranges::count_if(definitions, declares)));
    for (const auto& entry : definitions) {
      if (declares(entry)) base::WalkStructure(*this, entry);
    }
  }

  // An id whose kind numbers what it names the same in every build where the
  // body reads the same. The kinds above are read by what each names, and any
  // other kind has no reading here, so a name holding one does not compile.
  template <base::StableWithinBody Tag>
  void Interpret(base::Id<Tag> id) {
    AddNumber(id.value);
  }

  template <typename T>
  void Interpret(const T&) = delete;

 private:
  [[nodiscard]] auto Unit() const -> const CompilationUnit& {
    return names_->Unit();
  }

  // Every member of `declaration` but `skipped`.
  template <typename Declaration, typename Member>
  void ReadAllBut(const Declaration& declaration, const Member& skipped) {
    base::FieldAccess::ForEach(declaration, [&](const auto& member) {
      if (static_cast<const void*>(&member) != &skipped) {
        base::WalkStructure(*this, member);
      }
    });
  }

  TypeNames* names_;
  StableHasher out_;
};

auto TypeNames::Of(TypeId id) -> Fingerprint {
  if (const auto known = types_.find(id); known != types_.end()) {
    return known->second;
  }
  Naming naming(*this);
  base::WalkStructure(naming, unit_->types.Get(id));
  const Fingerprint named = naming.Finish();
  types_.emplace(id, named);
  return named;
}

auto TypeNames::Of(TypespecId id) -> Fingerprint {
  if (const auto known = typespecs_.find(id); known != typespecs_.end()) {
    return known->second;
  }
  Naming naming(*this);
  base::WalkStructure(naming, unit_->typespecs.Get(id));
  const Fingerprint named = naming.Finish();
  typespecs_.emplace(id, named);
  return named;
}

}  // namespace

// The identity reads every member as equality does, interpreting nothing, so
// the hasher itself is the reader.
auto IdentityOf(const CompilationUnit& unit) -> Fingerprint {
  StableHasher identity;
  base::WalkStructure(identity, unit);
  return identity.Finish();
}

auto IdentityOf(const StructuralScope& scope) -> Fingerprint {
  StableHasher identity;
  base::WalkStructure(identity, scope);
  return identity.Finish();
}

auto NameOf(const CompilationUnit& unit) -> Fingerprint {
  TypeNames names(unit);
  Naming naming(names);
  base::WalkStructure(naming, unit);
  return naming.Finish();
}

}  // namespace lyra::hir

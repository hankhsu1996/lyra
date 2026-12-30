#include "lyra/hir/structural_identity.hpp"

#include <algorithm>
#include <cstdint>
#include <iterator>
#include <string_view>
#include <type_traits>
#include <unordered_map>
#include <vector>

#include "lyra/base/fields.hpp"
#include "lyra/base/id.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/structural_walk.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/keyed_registry.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/specialization_name.hpp"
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

// Which part of a unit is read: the code it states, with or without the
// identifiers only the code itself names something by; or what the declarations
// of other units it holds say.
enum class Part : std::uint8_t { kCode, kCodeAsSpelled, kReadOfOtherUnits };

// Numbers positions in the order they are first asked for.
class FirstMeeting {
 public:
  auto Of(std::uint32_t position) -> std::uint64_t {
    return met_.try_emplace(position, met_.size()).first->second;
  }

 private:
  std::unordered_map<std::uint32_t, std::uint64_t> met_;
};

// What reading one part of a unit has met so far: what each type and typespec
// comes to, worked out the first time the reading meets it, and in which order
// it met the classes the code only holds handles to and the specializations
// (LRM 8.25) it names by position, since the position itself follows the order
// the unit's lowering met them in.
class Reading {
 public:
  Reading(const CompilationUnit& unit, Part part) : unit_(&unit), part_(part) {
  }

  [[nodiscard]] auto Unit() const -> const CompilationUnit& {
    return *unit_;
  }
  [[nodiscard]] auto PartRead() const -> Part {
    return part_;
  }

  auto Of(TypeId id) -> Fingerprint;
  auto Of(TypespecId id) -> Fingerprint;
  auto Of(HeldClass held) -> std::uint64_t {
    return held_classes_.Of(held.position);
  }
  auto Of(SpecializationPosition specialization) -> std::uint64_t {
    return specializations_.Of(specialization.position);
  }

 private:
  const CompilationUnit* unit_;
  Part part_;
  std::unordered_map<TypeId, Fingerprint> types_;
  std::unordered_map<TypespecId, Fingerprint> typespecs_;
  FirstMeeting held_classes_;
  FirstMeeting specializations_;
};

// Reads what a unit states by what it is: a type by its content, a declaration
// by the key every unit names it under.
class Reader {
 public:
  explicit Reader(Reading& reading) : reading_(&reading) {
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

  // Which class a handle is of means something where the code holds one, since
  // two it holds may be of one class. A declaration of another unit is read for
  // how it lies, which is the same whatever class a handle in it is of (LRM
  // 8.4).
  void Interpret(HeldClass held) {
    if (reading_->PartRead() != Part::kReadOfOtherUnits) {
      AddNumber(reading_->Of(held));
    }
  }
  void Interpret(SpecializationPosition specialization) {
    AddNumber(reading_->Of(specialization));
  }

  void Interpret(TypeId id) {
    out_.AddFingerprint(reading_->Of(id));
  }
  void Interpret(TypespecId id) {
    out_.AddFingerprint(reading_->Of(id));
  }
  void Interpret(ClassId id) {
    base::WalkStructure(*this, Unit().classes.NameOf(id));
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

  // The code names a declaration of another unit by its key, so of a registry
  // it reads only what the unit declares: each entry by its key, then what it
  // declares where that is settled, in the order the unit named them. What was
  // read of other units is each entry of theirs whose declaration the unit
  // holds, since one it only names says nothing here.
  template <typename Key, typename Id, typename Content>
  void Interpret(const KeyedRegistry<Key, Id, Content>& registry) {
    std::vector<Id> read;
    if (ReadsCode()) {
      read = registry.OwnIds();
    } else {
      std::ranges::copy_if(
          registry.ImportedIds(), std::back_inserter(read),
          [&](Id id) { return registry.HasContent(id); });
    }
    AddNumber(read.size());
    for (const Id id : read) {
      base::WalkStructure(*this, registry.KeyOf(id));
      const bool settled = registry.HasContent(id);
      AddNumber(settled ? 1 : 0);
      if (settled) base::WalkStructure(*this, registry.ContentOf(id));
    }
  }

  void Interpret(const TypeDefinitions& definitions) {
    const auto read = [&](const auto& entry) {
      return Unit().Declares(entry.first) == ReadsCode();
    };
    AddNumber(
        static_cast<std::uint64_t>(std::ranges::count_if(definitions, read)));
    for (const auto& entry : definitions) {
      if (read(entry)) base::WalkStructure(*this, entry);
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
    return reading_->Unit();
  }
  [[nodiscard]] auto ReadsCode() const -> bool {
    switch (reading_->PartRead()) {
      case Part::kCode:
      case Part::kCodeAsSpelled:
        return true;
      case Part::kReadOfOtherUnits:
        return false;
    }
    throw InternalError("structural identity: unknown Part");
  }

  // Every member of `declaration`, `spelling` only where the code is read as it
  // is spelled.
  template <typename Declaration, typename Member>
  void ReadAllBut(const Declaration& declaration, const Member& spelling) {
    base::FieldAccess::ForEach(declaration, [&](const auto& member) {
      if (reading_->PartRead() == Part::kCodeAsSpelled ||
          static_cast<const void*>(&member) != &spelling) {
        base::WalkStructure(*this, member);
      }
    });
  }

  Reading* reading_;
  StableHasher out_;
};

auto Reading::Of(TypeId id) -> Fingerprint {
  if (const auto known = types_.find(id); known != types_.end()) {
    return known->second;
  }
  Reader reader(*this);
  base::WalkStructure(reader, unit_->types.Get(id));
  const Fingerprint read = reader.Finish();
  types_.emplace(id, read);
  return read;
}

auto Reading::Of(TypespecId id) -> Fingerprint {
  if (const auto known = typespecs_.find(id); known != typespecs_.end()) {
    return known->second;
  }
  Reader reader(*this);
  base::WalkStructure(reader, unit_->typespecs.Get(id));
  const Fingerprint read = reader.Finish();
  typespecs_.emplace(id, read);
  return read;
}

}  // namespace

auto IdentityOf(const CompilationUnit& unit) -> Fingerprint {
  Reading code(unit, Part::kCodeAsSpelled);
  Reader identity(code);
  base::WalkStructure(identity, unit);

  Reading others(unit, Part::kReadOfOtherUnits);
  Reader declarations(others);
  base::WalkStructure(declarations, unit.type_definitions);
  base::WalkStructure(declarations, unit.namespaces);
  base::WalkStructure(declarations, unit.classes);
  base::WalkStructure(declarations, unit.covergroups);
  base::WalkStructure(declarations, unit.scope_classes);

  StableHasher whole;
  whole.AddFingerprint(identity.Finish());
  whole.AddFingerprint(declarations.Finish());
  return whole.Finish();
}

// The scope is held against others of one unit alone, so every member is read
// as equality compares it, interpreting nothing: the hasher itself is the
// reader.
auto IdentityOf(const StructuralScope& scope) -> Fingerprint {
  StableHasher identity;
  base::WalkStructure(identity, scope);
  return identity.Finish();
}

auto NameOf(const CompilationUnit& unit) -> Fingerprint {
  Reading code(unit, Part::kCode);
  Reader name(code);
  base::WalkStructure(name, unit);
  return name.Finish();
}

}  // namespace lyra::hir

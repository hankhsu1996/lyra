#pragma once

#include <cstddef>
#include <cstdint>
#include <format>
#include <map>
#include <optional>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/fields.hpp"
#include "lyra/base/id_range.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/keyed_registry.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

// Every class one compilation unit names: the ones it declares and the ones it
// reaches in other units, each under one identity and with what it declares.
// What a class's operations do is not here: it is the code of the scope
// replicating the class, held by that scope.
//
// A class variable may be declared before the class itself is, which is how two
// classes each hold a handle to the other and how one holds a handle to itself
// (LRM 8.27). So a class is nameable from the moment the source names it and
// complete only once its declaration is settled, and the two are answered
// separately: the identity arrives with the name, what the class declares
// arrives later.
//
// A pair naming this unit is one of its own classes -- a hierarchical name
// reaching another instance of this unit, or a signature naming one of this
// unit's classes, writes it that way -- so it lands on that class's identity,
// and one class is never two identities here.
class ClassRegistry {
 public:
  explicit ClassRegistry(std::string unit_name)
      : entries_(std::move(unit_name)) {
  }

  // A class this unit declares, at `path`. A class is one declaration of its
  // unit wherever its text was elaborated, so a path declared again is the
  // class already there.
  auto DeclareOwn(support::DefPath path) -> ClassId {
    return entries_
        .Enter(
            ClassEntryName{ClassKey{
                .unit_name = entries_.UnitName(),
                .class_path = std::move(path)}})
        .first;
  }

  // The class `key` names, given an identity the first time it enters.
  auto Import(const ClassKey& key) -> ClassId {
    if (const std::optional<ClassId> known = Find(key)) {
      return *known;
    }
    if (DeclaresItself(entries_.UnitName(), key)) {
      throw InternalError(
          std::format(
              "hir::ClassRegistry::Import: unit '{}' declares no class '{}' "
              "and a name reached one -- please report this as a bug",
              key.unit_name, support::DisplayOf(key.class_path)));
    }
    return entries_.Enter(ClassEntryName{key}).first;
  }

  // Names by position what the unit's code is the same for whichever it is,
  // once no more of the unit is to be lowered: each class of another unit whose
  // declaration the unit holds nothing of, since code that read nothing of a
  // class it reaches a handle of is code any other class would do for; and,
  // of a class it did read, which specialization it is of, since everything
  // read is held beside it. Every identity stays the class's own.
  void NameByPosition() {
    KeyedRegistry<ClassEntryName, ClassId, ClassDeclaration> named(
        entries_.UnitName());
    std::uint32_t held = 0;
    std::map<std::string, SpecializationPosition> specializations;
    const auto name_of = [&](ClassId id) -> ClassEntryName {
      if (entries_.IsOwn(id)) return entries_.KeyOf(id);
      if (!entries_.HasContent(id)) {
        return ClassEntryName{HeldClass{.position = held++}};
      }
      ClassKey key = KeyOf(id);
      if (const auto* specialization =
              std::get_if<std::string>(&key.specialization)) {
        const SpecializationPosition next{
            .position = static_cast<std::uint32_t>(specializations.size())};
        key.specialization =
            specializations.try_emplace(*specialization, next).first->second;
      }
      return ClassEntryName{std::move(key)};
    };
    for (const ClassId id : entries_.Ids()) {
      named.Enter(name_of(id));
      if (entries_.HasContent(id)) {
        named.SetContent(id, entries_.ContentOf(id));
      }
    }
    entries_ = std::move(named);
  }

  // The class `key` names, where it has an identity here already.
  [[nodiscard]] auto Find(const ClassKey& key) const -> std::optional<ClassId> {
    return entries_.Find(ClassEntryName{key});
  }

  // What the class declares: for a class of this unit, computed where it is
  // interned; for one of another unit, what that unit published, read back.
  void SetDeclaration(ClassId id, ClassDeclaration declaration) {
    entries_.SetContent(id, std::move(declaration));
  }

  [[nodiscard]] auto HasDeclaration(ClassId id) const -> bool {
    return entries_.HasContent(id);
  }

  [[nodiscard]] auto NameOf(ClassId id) const -> const ClassEntryName& {
    return entries_.KeyOf(id);
  }

  // Whether the unit states only that it holds handles to the class.
  [[nodiscard]] auto IsOnlyHeld(ClassId id) const -> bool {
    return std::holds_alternative<HeldClass>(NameOf(id).named);
  }

  // The key of a class the unit states more of than that.
  [[nodiscard]] auto KeyOf(ClassId id) const -> const ClassKey& {
    const auto* key = std::get_if<ClassKey>(&NameOf(id).named);
    if (key == nullptr) {
      throw InternalError(
          std::format(
              "hir::ClassRegistry::KeyOf: unit '{}' only holds handles to "
              "class {} and a reader asks which it is -- please report this as "
              "a bug",
              entries_.UnitName(), id.value));
    }
    return *key;
  }

  [[nodiscard]] auto PathOf(ClassId id) const -> const support::DefPath& {
    return KeyOf(id).class_path;
  }

  // Whether this unit declares the class, rather than reaching it in another.
  [[nodiscard]] auto IsOwn(ClassId id) const -> bool {
    return entries_.IsOwn(id);
  }

  // What the class declares, whichever unit declares it: the one answer to
  // every question about a class.
  [[nodiscard]] auto Declaration(ClassId id) const -> const ClassDeclaration& {
    return entries_.ContentOf(id);
  }

  // The class `id` extends, or nothing where it extends none.
  [[nodiscard]] auto BaseOf(ClassId id) const -> std::optional<ClassId> {
    return Declaration(id).base;
  }

  // Whether `id` is an interface class (LRM 8.26).
  [[nodiscard]] auto IsInterfaceClass(ClassId id) const -> bool {
    return Declaration(id).is_interface_class;
  }

  // The behavior (LRM 8.20) the method `method` answers, named by the method
  // that introduced it, or nothing where the method is in no dispatch.
  [[nodiscard]] auto BehaviorOf(const ClassMethodTarget& method) const
      -> std::optional<ClassMethodTarget> {
    return std::visit(
        Overloaded{
            [](const TypeAssociated&) -> std::optional<ClassMethodTarget> {
              return std::nullopt;
            },
            [](const NotVirtual&) -> std::optional<ClassMethodTarget> {
              return std::nullopt;
            },
            [&](const IntroducesVirtual&) -> std::optional<ClassMethodTarget> {
              return method;
            },
            [&](const OverridesVirtual& overriding)
                -> std::optional<ClassMethodTarget> {
              return overriding.overridden;
            }},
        Declaration(method.owner).methods.Get(method.method).dispatch);
  }

  [[nodiscard]] auto Ids() const -> base::IdRange<ClassId> {
    return entries_.Ids();
  }

  [[nodiscard]] auto size() const -> std::size_t {
    return entries_.size();
  }

  // The classes this unit declares, and those of other units it reaches, each
  // in the order it named them.
  [[nodiscard]] auto OwnIds() const -> std::vector<ClassId> {
    return entries_.OwnIds();
  }
  [[nodiscard]] auto ImportedIds() const -> std::vector<ClassId> {
    return entries_.ImportedIds();
  }

  auto operator==(const ClassRegistry&) const -> bool = default;

  // A structural walk reads what equality compares.
  static constexpr std::size_t kFieldCount = 1;

 private:
  friend struct base::FieldAccess;

  KeyedRegistry<ClassEntryName, ClassId, ClassDeclaration> entries_;
};

}  // namespace lyra::hir

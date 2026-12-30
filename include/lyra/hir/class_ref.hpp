#pragma once

#include <compare>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <string>
#include <variant>

#include "lyra/base/hash.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/field_id.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/static_property_id.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

// The name every unit gives one class: the unit declaring it and the class's
// path in that unit. The declaring unit and every unit reaching the class
// compute the same pair from the same declarations by the same deterministic
// function, so it is what a signature writes and what a symbol is spelled from.
// Inside one unit a class is named by its `ClassId` instead, which the unit's
// class table maps to and from this pair. A class of a specialization another
// unit names is told from the others the pair names by which one it is of.
struct ClassKey {
  std::string unit_name;
  support::DefPath class_path;
  SpecializationName specialization = {};

  auto operator<=>(const ClassKey&) const -> std::strong_ordering = default;
  // Two equal keys display their pair alike, which is all a pool needs of a
  // hash; equality decides which key is which.
  struct Hash {
    auto operator()(const ClassKey& key) const -> std::size_t {
      std::size_t seed = std::hash<std::string>{}(key.unit_name);
      base::HashField(seed, support::DisplayOf(key.class_path));
      return seed;
    }
  };
};

// A class the code of a specialization (LRM 8.25) only holds handles to, by its
// position among those. What the code does is the same whichever class that is,
// so it states none, and the specializations it is the same for state the same.
struct HeldClass {
  std::uint32_t position;

  auto operator<=>(const HeldClass&) const -> std::strong_ordering = default;
};

// How a unit's class table names an entry.
struct ClassEntryName {
  std::variant<ClassKey, HeldClass> named;

  auto operator<=>(const ClassEntryName&) const
      -> std::strong_ordering = default;
  struct Hash {
    auto operator()(const ClassEntryName& name) const -> std::size_t {
      return std::visit(
          Overloaded{
              [](const ClassKey& key) { return ClassKey::Hash{}(key); },
              [](const HeldClass& held) {
                return std::hash<std::uint32_t>{}(held.position);
              }},
          name.named);
    }
  };
};

// Whether the unit named `unit_name` itself declares the class `name` names,
// which it never does of one its code only holds.
[[nodiscard]] inline auto DeclaresItself(
    const std::string& unit_name, const ClassEntryName& name) -> bool {
  const auto* key = std::get_if<ClassKey>(&name.named);
  return key != nullptr && DeclaresItself(unit_name, *key);
}

// A class property (LRM 8.4) at an access site: the class declaring it, and
// which of that class's properties it is. The declaring class is the owner, not
// the receiver's class; the two coincide when the receiver's class declares the
// property itself and diverge when the property is inherited from a base.
struct ClassPropertyTarget {
  ClassId owner;
  FieldId field;

  auto operator==(const ClassPropertyTarget&) const -> bool = default;
};

// A class static property (LRM 8.9) at an access site: the declaring class and
// which of its static properties it is. Owner-qualified because the
// type-associated cell belongs to the declaring class even when the source
// reached it through a derived name.
struct ClassStaticPropertyTarget {
  ClassId owner;
  StaticPropertyId prop;

  auto operator<=>(const ClassStaticPropertyTarget&) const
      -> std::strong_ordering = default;
};

// A class method (LRM 8.6 / 8.10) at an access site: the declaring class and
// which of its methods it is. The declaring class is the owner, not the
// receiver's class.
//
// It also names a behavior (LRM 8.20) -- what a method overrides, what a call
// dispatches on, what an interface class's behavior is and is answered by --
// as the method that introduced it, which is the one identity every class
// overriding it agrees on.
struct ClassMethodTarget {
  ClassId owner;
  MethodId method;

  auto operator==(const ClassMethodTarget&) const -> bool = default;
};

}  // namespace lyra::hir

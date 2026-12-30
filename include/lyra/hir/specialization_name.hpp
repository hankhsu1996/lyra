#pragma once

#include <compare>
#include <cstdint>
#include <format>
#include <optional>
#include <string>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"

namespace lyra::hir {

// A specialization by its position among those a unit reaches declarations of.
struct SpecializationPosition {
  std::uint32_t position;

  auto operator<=>(const SpecializationPosition&) const
      -> std::strong_ordering = default;
};

// Which specialization of a generic class (LRM 8.25) a name reaching another
// unit means. The specializations publishing alike are one unit, declaring
// everything once, while what each declares is a type of its own: so the unit
// and the path in it say which declaration is named, and this says whose. There
// is none where the name stays in its own unit, or where the unit is no such
// group.
//
// It is the specialization's own name while the unit writing it is lowered,
// since what a specialization publishes is found by that. Which one it is is
// then the lowering's to say and not the code's, so finished code names a class
// of one by position.
using SpecializationName =
    std::variant<std::monostate, std::string, SpecializationPosition>;

// `name` as text telling it from every other the unit writing it names, or
// nothing where it names none.
[[nodiscard]] inline auto TextOf(const SpecializationName& name)
    -> std::optional<std::string> {
  return std::visit(
      Overloaded{
          [](const std::monostate&) -> std::optional<std::string> {
            return std::nullopt;
          },
          [](const std::string& specialization) -> std::optional<std::string> {
            return specialization;
          },
          [](const SpecializationPosition& at) -> std::optional<std::string> {
            return std::format("specialization {}", at.position);
          }},
      name);
}

// The name whatever `key` names was published under: its specialization's
// where it names one, and its unit's otherwise.
template <typename Key>
[[nodiscard]] auto PublisherOf(const Key& key) -> const std::string& {
  return *std::visit(
      Overloaded{
          [&](const std::monostate&) { return &key.unit_name; },
          [](const std::string& specialization) { return &specialization; },
          [](const SpecializationPosition&) -> const std::string* {
            throw InternalError(
                "hir::PublisherOf: finished code names a specialization by "
                "position and a reader asks which it is -- please report this "
                "as a bug");
          }},
      key.specialization);
}

// Whether the unit named `unit_name` itself declares what `key` names, rather
// than another unit, or a specialization that unit is grouped with where what
// `key` names may be one's.
template <typename Key>
[[nodiscard]] auto DeclaresItself(const std::string& unit_name, const Key& key)
    -> bool {
  if constexpr (requires { key.specialization; }) {
    return key.unit_name == unit_name &&
           std::holds_alternative<std::monostate>(key.specialization);
  } else {
    return key.unit_name == unit_name;
  }
}

// The specialization a body is lowered from, of a unit several may be.
struct OneSpecialization {
  std::string name;

  auto operator==(const OneSpecialization&) const -> bool = default;
};

// Any specialization of the unit whose code comes out this way.
struct AnySpecialization {
  auto operator==(const AnySpecialization&) const -> bool = default;
};

// Whose code a unit's body is: nothing where the unit is one definition's or
// one specialization's alone; one specialization's where the code states which
// it is -- a value it hands on under its type, a mode it keeps for the class;
// and any's otherwise.
using SpecializationOfCode =
    std::variant<std::monostate, OneSpecialization, AnySpecialization>;

}  // namespace lyra::hir

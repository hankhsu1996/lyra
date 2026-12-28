#pragma once

#include <optional>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::mir {

class CompilationUnit;

// The lifetime of an object of a class whose lineage passes through `of`.
// `base_of` answers the class a class extends, whichever unit defines it: an
// instance of another module is a class of that unit. An interface
// extends none, and only a value the program makes is ever one (LRM 8.26).
template <typename BaseOf>
[[nodiscard]] auto LifetimeOfLineage(const ClassRef& of, const BaseOf& base_of)
    -> support::ObjectLifetime {
  using support::ObjectLifetime;
  return std::visit(
      Overloaded{
          [&](const ClassId& cls) {
            const std::optional<ClassRef> base = base_of(cls);
            return base.has_value() ? LifetimeOfLineage(*base, base_of)
                                    : ObjectLifetime::kManaged;
          },
          [](const ObjectTreeRootRef&) { return ObjectLifetime::kStatic; },
          [](const ClassObjectRootRef&) { return ObjectLifetime::kManaged; },
          [](const ObjectRootRef&) { return ObjectLifetime::kManaged; }},
      of);
}

// The lifetime of the object a value of `reference` refers to, where its type
// says it refers to one: through a borrowed pointer, a managed reference or an
// unmanaged one, to an object of a class the program declares or of a library
// class, whose declaration states it, or to an object of the library's own or
// storage elsewhere that lives as its declaration says. A pointer or a
// reference states no lifetime of its own, so this is read off what it reaches.
// An owning pointer's referent ends with its owner, and any other storage lives
// as long as whatever holds it, so neither names an object.
[[nodiscard]] auto ReferentLifetime(
    const CompilationUnit& unit, TypeId reference)
    -> std::optional<support::ObjectLifetime>;

}  // namespace lyra::mir

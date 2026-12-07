#include "lyra/mir/object_lifetime.hpp"

#include <optional>
#include <variant>

#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::mir {

auto ObjectLifetimeOf(const CompilationUnit& unit, TypeId pointee)
    -> std::optional<support::ObjectLifetime> {
  const Type& reached = unit.types.Get(pointee);
  if (const auto* object = reached.As<ObjectType>()) {
    return LifetimeOfLineage(ClassRef{object->of}, [&](ClassId cls) {
      return unit.GetClass(cls).base;
    });
  }
  const auto* library = reached.As<LibraryType>();
  if (library == nullptr) {
    return std::nullopt;
  }
  const support::LibraryDeclData& declared =
      support::DeclarationOf(library->decl);
  if (declared.library_class.has_value()) {
    return declared.library_class->lifetime;
  }
  const auto* elsewhere =
      std::get_if<support::StorageElsewhere>(&declared.holding);
  if (elsewhere == nullptr) {
    return std::nullopt;
  }
  return elsewhere->lifetime;
}

}  // namespace lyra::mir

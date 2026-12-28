#include "lyra/mir/object_lifetime.hpp"

#include <optional>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::mir {

namespace {

// The lifetime of the object `pointee`, where it is one.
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
  using Lifetime = std::optional<support::ObjectLifetime>;
  return std::visit(
      Overloaded{
          [](const support::OwnObject& own) { return own.lifetime; },
          [](const support::StorageElsewhere& elsewhere) {
            return elsewhere.lifetime;
          },
          [](const support::DomainObject&) -> Lifetime { return std::nullopt; },
          [](const support::LaidOutByType&) -> Lifetime {
            return std::nullopt;
          },
          [](const support::ForeignData&) -> Lifetime { return std::nullopt; }},
      declared.holding);
}

}  // namespace

auto ReferentLifetime(const CompilationUnit& unit, TypeId reference)
    -> std::optional<support::ObjectLifetime> {
  const Type& type = unit.types.Get(reference);
  if (const auto* pointer = type.As<PointerType>()) {
    return pointer->ownership == PointerOwnership::kBorrowed
               ? ObjectLifetimeOf(unit, pointer->pointee)
               : std::nullopt;
  }
  if (const auto* managed = type.As<ManagedRefType>()) {
    return ObjectLifetimeOf(unit, managed->pointee);
  }
  if (const auto* unmanaged = type.As<UnmanagedRefType>()) {
    return ObjectLifetimeOf(unit, unmanaged->pointee);
  }
  return std::nullopt;
}

}  // namespace lyra::mir

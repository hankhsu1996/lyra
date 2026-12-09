#include "lyra/support/runtime_object.hpp"

#include <optional>
#include <string_view>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/value_domain.hpp"

namespace lyra::support {

auto ObjectOf(LibraryDecl decl) -> std::optional<RuntimeObject> {
  using Object = std::optional<RuntimeObject>;
  return std::visit(
      Overloaded{
          [](const DomainObject& held) -> Object { return held.domain; },
          // A value laid out by its type is no object of an entry's.
          [](const LaidOutByType&) -> Object { return std::nullopt; },
          [&](const OwnObject& own) -> Object {
            if (!own.by_value.has_value()) {
              return std::nullopt;
            }
            return decl;
          },
          [](const StorageElsewhere&) -> Object { return std::nullopt; },
          // C data is held as itself, as a machine value is.
          [](const ForeignData&) -> Object { return std::nullopt; }},
      DeclarationOf(decl).holding);
}

namespace {

auto LibraryObjectName(LibraryObject object) -> std::string_view {
  switch (object) {
    case LibraryObject::kPromise:
      return "promise";
    case LibraryObject::kSharedPointer:
      return "shared_pointer";
  }
  throw InternalError("runtime object: unknown library object");
}

}  // namespace

auto IsTriviallyCopyable(const RuntimeObject& object) -> bool {
  const auto* decl = std::get_if<LibraryDecl>(&object);
  if (decl == nullptr) {
    return false;
  }
  const auto* own = std::get_if<OwnObject>(&DeclarationOf(*decl).holding);
  return own != nullptr && own->trivially_copyable;
}

auto RuntimeObjectName(const RuntimeObject& object) -> std::string_view {
  using Name = std::string_view;
  return std::visit(
      Overloaded{
          [](ValueDomain domain) -> Name { return ValueDomainName(domain); },
          [](LibraryDecl decl) -> Name { return OwnObjectEntries(decl); },
          [](LibraryObject library) -> Name {
            return LibraryObjectName(library);
          }},
      object);
}

}  // namespace lyra::support

#include "lyra/support/imported_library_class.hpp"

#include <array>
#include <optional>
#include <string_view>

#include "lyra/base/internal_error.hpp"

namespace lyra::support {

namespace {

constexpr std::array kEveryImportedLibraryClass{ImportedLibraryClass::kProcess};

}  // namespace

auto ImportedLibraryClassName(ImportedLibraryClass klass) -> std::string_view {
  switch (klass) {
    case ImportedLibraryClass::kProcess:
      return "process";
  }
  throw InternalError("ImportedLibraryClassName: unknown imported class");
}

auto ImportedLibraryClassNamed(std::string_view name)
    -> std::optional<ImportedLibraryClass> {
  for (const ImportedLibraryClass klass : kEveryImportedLibraryClass) {
    if (ImportedLibraryClassName(klass) == name) {
      return klass;
    }
  }
  return std::nullopt;
}

}  // namespace lyra::support

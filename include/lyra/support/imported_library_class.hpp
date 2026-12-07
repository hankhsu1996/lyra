#pragma once

#include <cstdint>
#include <optional>
#include <string_view>

namespace lyra::support {

// A nominal class the runtime library defines once and every unit imports by
// reference, one whose state only the scheduler holds (LRM 9.7 `process`). The
// identity names which library class; the members, methods, and handle
// realization live in the runtime, not in a per-unit declaration. Shared by HIR
// and MIR, like BuiltinFn.
enum class ImportedLibraryClass : std::uint8_t {
  kProcess,
};

// The SystemVerilog source name of an imported library class.
auto ImportedLibraryClassName(ImportedLibraryClass klass) -> std::string_view;

// The imported library class a source name denotes, or nothing where the
// library defines none by that name. A name resolves against the same spelling
// a name is printed from, so a class the library gains is spelled once and both
// directions follow.
auto ImportedLibraryClassNamed(std::string_view name)
    -> std::optional<ImportedLibraryClass>;

}  // namespace lyra::support

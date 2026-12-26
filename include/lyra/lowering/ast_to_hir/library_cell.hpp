#pragma once

// A design element as a cell of a library (LRM 33.2.1). Every reading of a
// source file is compiled into one library, the default one where no library
// declaration matches it (LRM 33.3.1). A name is unique inside a library among
// the design elements declared outside every other, so the library and the name
// together say which of those is meant where the name alone does not.

#include <string>
#include <string_view>

namespace slang::ast {
class DefinitionSymbol;
class InstanceBodySymbol;
class Symbol;
}  // namespace slang::ast

namespace slang {
struct SourceLibrary;
}  // namespace slang

namespace lyra::lowering::ast_to_hir {

// Whether `definition` is declared inside another design element (LRM 23.4).
// One is named in that element's own name space, so a library and its name do
// not say which it is, as they do for one declared outside every other.
[[nodiscard]] auto IsNested(const slang::ast::DefinitionSymbol& definition)
    -> bool;

// The body `nested`, a nested design element, is declared in. The standard lets
// one be declared only among another's items (LRM 23.4), so there always is
// one.
[[nodiscard]] auto BodyDeclaring(const slang::ast::DefinitionSymbol& nested)
    -> const slang::ast::InstanceBodySymbol&;

// `name` as a person writes it in `library`: `name` in the default library and
// `library.name` in any other (LRM 33.2.1).
[[nodiscard]] auto NameInLibrary(
    const slang::SourceLibrary& library, std::string_view name) -> std::string;

// The cell as a person writes it: `cell` in the default library and
// `library.cell` in any other, which is how a top-level cell and a
// configuration's use clause are spelled (LRM 33.2.1).
[[nodiscard]] auto CellName(const slang::ast::DefinitionSymbol& cell)
    -> std::string;

// The library the text of `unit`, a design element's body, a package or a
// compilation-unit scope, was compiled into (LRM 33.3).
[[nodiscard]] auto LibraryOf(const slang::ast::Symbol& unit)
    -> std::string_view;

// The cell name of `unit`, a design element's body, a package or a
// compilation-unit scope, which with its library is what LRM 33.7 has a `%l`
// print. A cell's name is that of the design element (LRM 33.2.1), a package
// being one, and a module declared inside another has instances of its own,
// which its own name is printed for. The compilation-unit scope is no design
// element, and the standard gives its text no cell to print, so it is written
// `$unit`, the name LRM 3.12.1 gives that scope.
[[nodiscard]] auto CellOf(const slang::ast::Symbol& unit) -> std::string_view;

}  // namespace lyra::lowering::ast_to_hir

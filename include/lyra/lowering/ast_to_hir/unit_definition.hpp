#pragma once

#include <string_view>

#include <slang/ast/Scope.h>
#include <slang/ast/SemanticFacts.h>
#include <slang/ast/Symbol.h>

#include "lyra/hir/unit_definition.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::lowering::ast_to_hir {

// The kind of design element a definition of `kind` is.
[[nodiscard]] auto DesignElementKindOf(slang::ast::DefinitionKind kind)
    -> hir::DesignElementKind;

// The pull a definition written under `drive` gives its unconnected inputs.
[[nodiscard]] auto UnconnectedDriveOf(slang::ast::UnconnectedDrive drive)
    -> support::UnconnectedDrive;

// What the source states of the definition the unit at `home` is lowered
// from: a design element's body, a package, a `$unit` scope, or a
// specialization of a parameterized class lowered on its own, whose text lies
// in the scope `text_scope`, and which the source names `source_name`.
[[nodiscard]] auto UnitDefinitionOf(
    const slang::ast::Symbol& home, const slang::ast::Scope& text_scope,
    std::string_view source_name) -> hir::UnitDefinition;

}  // namespace lyra::lowering::ast_to_hir

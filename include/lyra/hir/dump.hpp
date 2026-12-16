#pragma once

#include <string>

#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/lowering.hpp"

namespace lyra::hir {

// What one specialization of a unit states: its implementation, then how its
// objects are built.
auto DumpHir(const Lowering& lowered) -> std::string;

// What an implementation states as code, written so that implementations of
// equal code write equal text. It leaves out the construction of any
// specialization of it and the name of any variable a procedure declares,
// which no code depends on, and names each class and type by what it is
// rather than by where the unit happened to number it, as rustc hashes a
// definition by its path and a type by its structure. Only the unit's own
// declarations are listed; one of another unit is named and never restated.
auto DumpImplementation(const CompilationUnit& unit) -> std::string;

// What `scope`, a scope of `unit`, states, in the same text: equal scopes
// write equal text, so two scopes whose texts differ are two.
auto DumpScope(const CompilationUnit& unit, const StructuralScope& scope)
    -> std::string;

}  // namespace lyra::hir

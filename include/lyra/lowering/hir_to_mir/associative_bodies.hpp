#pragma once

#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// The body answering `source` at an associative array (LRM 7.8, 7.9), built
// from the declaration MIR states for it: an item of a library trait the
// array's type implements, one of its own methods, or an item of a language
// trait it implements. Each is a program over the element type's and the index
// type's own operations and the library's core, which keeps the entries'
// storage and the order the language fixes for the index.
[[nodiscard]] auto BuildAssociativeOperationBody(
    const mir::CompilationUnit& unit, const mir::TypeOperationTarget& source)
    -> mir::CallableCode;

// The walk's step into the entry of an associative array of type `array` whose
// index lies at `index`, an address (LRM 18.4): entered by that index, the
// record of the index type and the kind of index that orders the entries (LRM
// 7.8).
[[nodiscard]] auto RandomWalkEnterEntry(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId array,
    mir::ExprId index) -> RandomWalkCall;

}  // namespace lyra::lowering::hir_to_mir

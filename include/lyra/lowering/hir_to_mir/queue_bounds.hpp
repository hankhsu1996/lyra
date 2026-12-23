#pragma once

#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// How many elements a queue may hold is stated by the declaration of the
// variable holding it, not by its type: queues of different bounds are of
// equivalent types (LRM 6.22.2) and an assignment between them leaves each its
// own bound (LRM 7.10.5). So an array takes its bounds as it is built, for each
// of its dimensions down to the last that is a queue, and keeps them.

// Whether a variable declared at `type` comes to hold a queue its declaration
// bounds: as the value itself, as an element of an array, or as a member of a
// structure. A union starts with no member (LRM 11.9), and naming one builds it
// as its own declaration says.
[[nodiscard]] auto HoldsBoundedQueue(
    const UnitLowerer& unit_lowerer, hir::TypeId type) -> bool;

// The one type standing for every type that differs from `type` only in the
// bounds of its queue dimensions, as clang's `getUnqualifiedArrayType` answers
// for the qualifiers of an array's elements. It is the first of them the unit
// asked about, whose own bounds therefore say nothing, since the unit need not
// hold the one that states none. A body of the unit that takes a value and does
// nothing that depends on a bound is built for this type, so it is shared by
// variables of every bound.
[[nodiscard]] auto CanonicalTypeUpToBounds(
    UnitLowerer& unit_lowerer, hir::TypeId type) -> hir::TypeId;

// The bounds a variable declared at `type` is built with, each queue dimension
// at the bound the declaration gives it; and those of a value no declaration
// states any for, none of whose queues has one. Each is the address of a
// constant of the unit, and no address where the type has no queue dimension.
[[nodiscard]] auto BuildDeclaredBounds(
    const UnitLowerer& unit_lowerer, mir::Builder block, hir::TypeId type)
    -> mir::ExprId;
[[nodiscard]] auto BuildUnbounded(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type)
    -> mir::ExprId;

// The bounds each element of an array of `array_type` built with `bounds` is
// built with, and no address where an element has no queue dimension.
[[nodiscard]] auto BuildElementBounds(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId bounds,
    mir::TypeId array_type) -> mir::ExprId;

}  // namespace lyra::lowering::hir_to_mir

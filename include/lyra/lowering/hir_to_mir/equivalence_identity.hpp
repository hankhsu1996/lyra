#pragma once

#include <string>

#include "lyra/hir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

class UnitLowerer;

// The text every type equivalent to `type` shares and no other type does (LRM
// 6.22.2), which a value of `dynamic_type` is kept with and tested by when it
// is received (LRM 15.4.5). Equivalence follows a type's own structure where
// the standard says it does -- an integral type is its width, its states and
// its signedness, an array its kind, its element and its count -- and its
// declaration where the standard identifies a type by one: an enumeration, a
// structure, a union, a class. A declaration is named by its unit and its path
// in that unit, so every unit computes the same text for one type alone, as
// rustc computes a type's `TypeId` in any crate.
[[nodiscard]] auto EquivalenceIdentityOf(
    const UnitLowerer& unit_lowerer, hir::TypeId type) -> std::string;

}  // namespace lyra::lowering::hir_to_mir

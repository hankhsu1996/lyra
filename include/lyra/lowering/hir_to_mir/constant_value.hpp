#pragma once

#include "lyra/hir/constant_value.hpp"
#include "lyra/hir/resolved_value_id.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// A value the front end settled -- a parameter's, a member's default (LRM
// 7.2.2) -- at `type`. A structure or a fixed-size unpacked array whose every
// part is data, an integral value or a real, is a constant the unit holds once,
// which a read reads where it lies, as clang emits an aggregate whose `APValue`
// it holds as a global constant. Any other value is built where it is read: a
// scalar as its literal, and a structure or an array as its parts composed,
// each part the same way.
[[nodiscard]] auto LowerHirConstantValue(
    const mir::CompilationUnit& unit, mir::Builder block,
    const hir::ConstantValue& value, mir::TypeId type) -> mir::Expr;

// The value at `position`, of type `type`, among those the run-time class the
// body runs as states (LRM 8.25). It lies where that class states it, and a
// string, which owns its storage, is made of the text stated there, as a string
// literal is made of its own.
[[nodiscard]] auto BuildResolvedValue(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    hir::ResolvedValueId position, mir::TypeId type) -> mir::Expr;

}  // namespace lyra::lowering::hir_to_mir

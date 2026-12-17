#pragma once

#include "lyra/base/translation.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/derived_part.hpp"
#include "lyra/hir/derived_position_id.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"

namespace lyra::lowering::hir_to_mir {

// Each number of a part `scope` derives, as the machine `int64` the
// constructor `frame` lowers computes it, where `indices` holds each index an
// object reads, lowered once. Every step of the numbering is computed once and
// held in a local of the constructor, as clang emits an array subscript's
// index once for its bound and its address both.
[[nodiscard]] auto BuildDerivedPositions(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const hir::CompilationUnit& hir_unit, const hir::StructuralScope& scope,
    const base::Translation<hir::PerObjectIndexId, mir::ExprId>& indices)
    -> base::Translation<hir::DerivedPositionId, mir::ExprId>;

}  // namespace lyra::lowering::hir_to_mir

#pragma once

#include "lyra/hir/assertion.hpp"
#include "lyra/hir/procedural_body.hpp"

namespace lyra::lowering::hir_to_mir {

// What the text of a sequence tells of its matches, whatever its Booleans come
// to.

// Whether it matches empty (LRM 16.9.2.1).
[[nodiscard]] auto CanMatchEmpty(
    const hir::ProceduralBody& body, hir::SequenceExprId id) -> bool;

// Whether some ticks give it a match that is not empty, which is what LRM
// 16.12.22 calls nondegenerate. A tick can satisfy a Boolean and its negation
// alike there (Annex F.5), so the operators alone tell.
[[nodiscard]] auto IsNondegenerate(
    const hir::ProceduralBody& body, hir::SequenceExprId id) -> bool;

// Whether `item` calls a subroutine, which it does once for each attempt that
// comes to it, rather than set a local variable.
[[nodiscard]] auto CallsSubroutine(
    const hir::ProceduralBody& body, const hir::MatchItem& item) -> bool;

// Whether a subroutine is called at the end of a match of a part of it (LRM
// 16.11).
[[nodiscard]] auto CallsSubroutine(
    const hir::ProceduralBody& body, hir::SequenceExprId id) -> bool;

}  // namespace lyra::lowering::hir_to_mir

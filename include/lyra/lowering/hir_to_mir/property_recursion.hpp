#pragma once

#include <set>

#include "lyra/hir/assertion.hpp"
#include "lyra/hir/procedural_body.hpp"

namespace lyra::lowering::hir_to_mir {

// The instantiations that `instantiation` is entered again through, itself
// among them, where it is recursive (LRM 16.12.17), and none where it is not.
[[nodiscard]] auto EnteredAgainWith(
    const hir::ProceduralBody& body, hir::PropertyInstantiationId instantiation)
    -> std::set<hir::PropertyInstantiationId>;

// Whether the text of the property `id` has an instance of one of
// `instantiations`.
[[nodiscard]] auto Instantiates(
    const hir::ProceduralBody& body, hir::PropertyExprId id,
    const std::set<hir::PropertyInstantiationId>& instantiations) -> bool;

}  // namespace lyra::lowering::hir_to_mir

#pragma once

#include <span>
#include <vector>

#include "lyra/base/id.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

struct SavedOperandIdTag {
  static constexpr bool kStableWithinBody = true;
};
using SavedOperandId = base::Id<SavedOperandIdTag>;

// One value an assertion in a procedure saves where its statement is reached
// (LRM 16.14.6.1): an automatic variable of the procedure, which every one of
// `reads` is a read of, or the one constant cast among them.
struct SavedOperand {
  std::vector<hir::ExprId> reads;
};

// The type of the value `operand`, one of a statement of `body`, saves.
[[nodiscard]] auto TypeOfSaved(
    const hir::ProceduralBody& body, const SavedOperand& operand)
    -> hir::TypeId;

// What `assertion`, a statement of `body`, saves, whether its property, its
// disable condition or its action block reads it. An attempt has these values
// for as long as it lasts, as a lambda has its by-value captures.
//
// `within` are the scopes the statement stands in, from the body's outermost
// down, whose automatic variables are the procedure's. One the action block
// declares lies in a scope below them and is its own.
[[nodiscard]] auto SavedOperandsOf(
    const hir::ProceduralBody& body,
    const base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>&
        scopes,
    std::span<const hir::ProceduralScopeId> within,
    const hir::ConcurrentAssertion& assertion) -> std::vector<SavedOperand>;

}  // namespace lyra::lowering::hir_to_mir

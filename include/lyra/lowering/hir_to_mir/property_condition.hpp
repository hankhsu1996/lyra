#pragma once

#include <variant>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/mir/local.hpp"

namespace lyra::lowering::hir_to_mir {

class ProcessLowerer;
struct WalkFrame;

// A Boolean the property reads at a tick, as of the Preponed region of its
// time step (LRM 16.5.1).
struct BooleanCondition {
  hir::ExprId expr;
};

// Whether a `case` property's subject matches one of an item's labels as a
// case statement compares them (LRM 16.12.16, 12.5). The items before it in
// the property have not matched where this is asked.
struct CaseItemCondition {
  hir::ExprId subject;
  std::vector<hir::ExprId> labels;
};

using PropertyCondition = std::variant<BooleanCondition, CaseItemCondition>;

// A machine boolean local of `frame`'s block holding whether `condition`
// holds, every expression it reads lowered into that frame. A Boolean holds
// where its value is true; a case item where its subject matches one of its
// labels, each label tried only where the ones before it did not match.
[[nodiscard]] auto DeclareWhetherHolds(
    ProcessLowerer& action, const WalkFrame& frame,
    const PropertyCondition& condition) -> diag::Result<mir::LocalId>;

}  // namespace lyra::lowering::hir_to_mir

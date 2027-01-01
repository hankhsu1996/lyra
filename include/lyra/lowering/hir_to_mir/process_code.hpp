#pragma once

#include <expected>
#include <optional>

#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/support/waits_on_every_input.hpp"

namespace lyra::lowering::hir_to_mir {

// The function saying which of what a process waits for its result rests on, or
// why it has none.
using DemandedCode =
    std::expected<mir::CallableCode, support::WaitsOnEveryInput>;

// The code of a static process: the body it runs, the summary of what it
// accesses, from which the run reads what it writes before it runs, none where
// the run is told nothing ahead, the function saying which of what it waits for
// its result rests on, or why there is none, and the member of the object it
// runs on that a `disable` finds it by, none where it enters nothing one can
// name (LRM 9.6.2).
struct ProcessCode {
  mir::CallableCode body;
  std::optional<mir::ConstantId> summary;
  DemandedCode demanded;
  std::optional<mir::ClassFieldTarget> activation;
};

}  // namespace lyra::lowering::hir_to_mir

#pragma once

#include <optional>

#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/constant_id.hpp"

namespace lyra::lowering::hir_to_mir {

// The code of a static process: the body it runs, and the summary of what it
// accesses, from which the run reads what it writes before it runs, none where
// the run is told nothing ahead.
struct ProcessCode {
  mir::CallableCode body;
  std::optional<mir::ConstantId> summary;
};

}  // namespace lyra::lowering::hir_to_mir

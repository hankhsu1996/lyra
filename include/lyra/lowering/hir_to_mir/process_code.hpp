#pragma once

#include <optional>

#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/expr.hpp"

namespace lyra::lowering::hir_to_mir {

// The code of a static process: the body it runs, the summary of what it
// accesses, from which the run reads what it writes before it runs, none where
// the run is told nothing ahead, the function saying which of what it waits for
// its result rests on, none where that could leave nothing out or is not
// stated, and the member of the object it runs on that a `disable` finds it by,
// none where it enters nothing one can name (LRM 9.6.2).
struct ProcessCode {
  mir::CallableCode body;
  std::optional<mir::ConstantId> summary;
  std::optional<mir::CallableCode> demanded;
  std::optional<mir::ClassFieldTarget> activation;
};

}  // namespace lyra::lowering::hir_to_mir

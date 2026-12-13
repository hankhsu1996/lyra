#pragma once

#include <optional>

#include "lyra/mir/callable_code.hpp"

namespace lyra::lowering::hir_to_mir {

// The code of a static process: the body it runs, and the hints it states to
// the run before it runs (`abi::StateProcessHints`), none where it states
// none.
struct ProcessCode {
  mir::CallableCode body;
  std::optional<mir::CallableCode> hints;
};

}  // namespace lyra::lowering::hir_to_mir

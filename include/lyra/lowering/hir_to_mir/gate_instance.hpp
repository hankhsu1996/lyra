#pragma once

#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/gate_instance.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_code.hpp"

namespace lyra::lowering::hir_to_mir {

// The drives a gate instance makes (LRM 28.3), one for each output it has,
// each the body a driver registration runs. Each is a continuous drive of its
// output at the instance's strength, taking its delay as a gate's change does
// (LRM 28.16): an n-input gate's the logic its type names over its inputs, an
// n-output gate's its input, a three-state driver's its data where its control
// enables it (LRM 28.6), and a pull source's its one value (LRM 28.10).
auto LowerGateInstance(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& resolve_frame, const WalkFrame& init_frame,
    const hir::GateInstance& gate)
    -> diag::Result<std::vector<mir::CallableCode>>;

}  // namespace lyra::lowering::hir_to_mir

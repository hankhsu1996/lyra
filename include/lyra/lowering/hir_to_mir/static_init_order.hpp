#pragma once

#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

// Appends to `block` what has to be initialized ahead of `initializers`, which
// give static storage its declared values (LRM 10.5): each other namespace
// whose cells they read, and each run-time class the program states that they
// name. Each claims its own bring-up, so one asked for twice runs once and a
// cycle among them ends. The order the standard leaves open is therefore these
// calls executed.
void AppendInitializationOfWhatIsUsed(
    const UnitLowerer& unit_lowerer, mir::Builder block,
    const mir::Block& initializers);

}  // namespace lyra::lowering::hir_to_mir

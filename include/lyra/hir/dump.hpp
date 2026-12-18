#pragma once

#include <string>

#include "lyra/hir/lowering.hpp"

namespace lyra::hir {

// What one specialization of a unit states: its implementation, then how its
// objects are built.
auto DumpHir(const Lowering& lowered) -> std::string;

}  // namespace lyra::hir

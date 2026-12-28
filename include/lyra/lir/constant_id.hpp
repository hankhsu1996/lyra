#pragma once

#include "lyra/base/id.hpp"

namespace lyra::lir {

// Identity of one value a LIR compilation unit settled before the program
// runs: the same position the semantic unit holds it at, so an operand and a
// constant naming another say which one.
struct ConstantIdTag {};
using ConstantId = base::Id<ConstantIdTag>;

}  // namespace lyra::lir

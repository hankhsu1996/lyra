#pragma once

#include <cstdint>

namespace lyra::mir {

// What a unit of MIR is allowed to hold narrows as it is converted, as rustc's
// `MirPhase` names the dialects its MIR passes through. Each phase after the
// first is named by the conversion that brought the unit there, as LLVM names
// a machine function's `Legalized` and `Selected` properties, and holds what
// that conversion leaves true.
enum class Phase : std::uint8_t {
  // As HIR-to-MIR states it.
  kBuilt,
  // Every construct is one the backends accept: every operator over an integral
  // value wider than a machine operates on at once is a call of its type's
  // operation, where the library does not carry it out at every width and it
  // takes more than the low part; every class handle is opened by the
  // library's call, every callee reporting at its caller is handed where it
  // was called, no node keeps two operands a target could run in the other
  // order to another answer, every access of a tagged union's member the
  // source selects is preceded by its check of the tag, and no frame holds a
  // value too large for one.
  kLegalized,
};

}  // namespace lyra::mir

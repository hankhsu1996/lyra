#pragma once

#include "lyra/lir/compilation_unit.hpp"
#include "lyra/stable_hash/fingerprint.hpp"

namespace lyra::lir {

// The fingerprint of everything a unit's LIR says. Two units have one exactly
// where they hold the same things at the same identities, and lowering the same
// unit again gives each identity the same number, so what is made from a unit's
// LIR alone is keyed by it, as rustc keys what it makes from a body's MIR by
// the stable hash of that body.
[[nodiscard]] auto IdentityOf(const CompilationUnit& unit)
    -> stable_hash::Fingerprint;

}  // namespace lyra::lir

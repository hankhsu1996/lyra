#pragma once

#include <span>

#include "lyra/runtime/value_set.hpp"

namespace lyra::runtime {

// Whether values that must all differ can each be a number of its own, each one
// a number of its set in `domains`. It is a matching of the values to the
// numbers (as a constraint solver decides that variables all differ; Regin,
// AAAI 1994), numbers in the same of the sets standing as one, so it costs by
// the ranges and not by how many numbers they hold.
[[nodiscard]] auto CanAllDiffer(std::span<const ValueSet> domains) -> bool;

}  // namespace lyra::runtime

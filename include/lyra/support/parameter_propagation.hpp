#pragma once

#include <cstdint>

namespace lyra::support {

// How a read of a parameter each object of a unit holds is compiled. Every
// parameter is fixed before the run (LRM 6.20), so either is the same program:
// read from the object, so a body depends on its own instance alone and an edit
// to the value one instance is handed recompiles no body of its unit; or, where
// every object of the unit holds one value, read as that value, so the code
// reading it folds, and a body then depends on what every instance of its unit
// is handed.
enum class ParameterPropagation : std::uint8_t {
  kNone,
  kWhereEveryObjectAgrees,
};

}  // namespace lyra::support

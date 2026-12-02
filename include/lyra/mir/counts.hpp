#pragma once

#include <cstdint>
#include <vector>

#include "lyra/mir/compilation_unit.hpp"
#include "lyra/statistics/statistics.hpp"

namespace lyra::mir {

// How many of each kind of thing `unit` holds: one count per pool of the unit,
// a class's pools summed over its classes, one more for the bodies whose
// result is a coroutine, which is what a body that waits costs beyond one that
// does not, and the statements of every body the unit holds. The size of what
// a unit leaves behind cannot tell code from data, and a declaration the
// compiler describes by data adds to it as surely as one it compiles code for;
// the statements tell the two apart.
[[nodiscard]] auto CountsOf(const CompilationUnit& unit)
    -> std::vector<statistics::Count>;

// How deep `unit`'s bodies nest, at the deepest, their blocks and the
// expressions in them alike. Every consumer walks a body by its nesting and a
// target compiler bounds how deeply text may nest, so a depth that follows how
// much the source wrote rather than how deeply it nested is what breaks a
// build.
[[nodiscard]] auto NestingDepthOf(const CompilationUnit& unit) -> std::uint64_t;

}  // namespace lyra::mir

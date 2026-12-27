#pragma once

#include "lyra/mir/compilation_unit.hpp"

namespace lyra::mir_transform {

// Makes each write into part of what a variable holds one call, of a function
// the unit declares once for every write of the same shape, so a body costs
// its target what its statements are and not what a write does for whoever
// watches the variable. What the write is handed -- the variable, the indices,
// the value -- is evaluated where the write stands, in the order it was, and
// everything else, from the position an index names to the write's end, is the
// function's, so a body holds no index at a second width beside its own:
//
//   write_part(&self.a, i, v)
//
//   fn write_part(variable, i, v):
//       held = variable.unwatched_contents()
//       if held is null: { write_part_told(variable, i, v); return }
//       (*held)[i] = v
//
//   #[inline(never)] fn write_part_told(variable, i, v):
//       *designate_element(designate_whole(open_for_write(variable)), i) = v
//
// The first is small, so a target may repeat it where it is called. A write
// opened on something that does not answer whether anything watches -- a net's
// driver, an object -- is one function, opening it as the second does.
auto OutlineWrites(mir::CompilationUnit unit) -> mir::CompilationUnit;

}  // namespace lyra::mir_transform

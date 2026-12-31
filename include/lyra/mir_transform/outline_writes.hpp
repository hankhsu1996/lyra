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
//       if held is null: return write_part_compared(variable, i, v)
//       (*held)[i] = v
//
//   #[inline(never)] fn write_part_compared(variable, i, v):
//       place = variable.unoverridden_contents()
//       if place is not null and i names an element of *place:
//           if (*place)[i] is v: return
//           variable.replace_part(&(*place)[i], v, [i])
//           return
//       write_part_told(variable, i, v)
//
//   #[inline(never)] fn write_part_told(variable, i, v):
//       *designate_element(designate_whole(open_for_write(variable)), i) = v
//
// The first is small enough to be repeated wherever a write stands, and takes
// no storage of its own, so a process that waits beside its writes keeps
// nothing for them.
//
// A write of an integral part, whole or some bits of it, replaces the bits it
// gives a value from the first of them, `variable.replace_bits(&part, first, v,
// steps)`, so what it costs is the words those lie in.
//
// A write of the value a part already holds is no event for anything waiting on
// the variable (LRM 4.3), so the second compares before the write is opened,
// which is all such a write then costs. It compares where that is the whole of
// the question: the write gives one part one value, and the part is there. A
// write that works its value out of the part, or makes the part, has no second
// function and is told whole, as is one of a variable an override was ever
// begun over, beneath which an equal write is kept (LRM 10.6.2). A write opened
// on something that does not answer whether anything watches -- a net's driver,
// an object -- is one function, opening it as the last does.
auto OutlineWrites(mir::CompilationUnit unit) -> mir::CompilationUnit;

}  // namespace lyra::mir_transform

#pragma once

#include "lyra/mir/compilation_unit.hpp"

namespace lyra::mir_transform {

// Makes the processes of an object that work out values from the same inputs
// one process, whose pass runs theirs one after another, each after those whose
// values it reads:
//
//   assign x = a & b;
//   assign y = x | a;          pass(self) { x(self); y(self); z(self); }
//   always_comb z = x ^ b;     waits on a and b
//
// A process rests on the values it reads, a value another process of the
// object writes standing for what that process rests on. Those resting on
// exactly the same values join, a value being the part of a variable a process
// reads and not the variable. So a change of one runs only processes that rest
// on what changed, and of an array each of whose elements a process of its own
// reads, a write of one element runs one process however many there are. And a
// path out of a joined process through the rest of the design and back into one
// enters through a value every one of them rests on, so the processes apart
// already had that loop, and joining them adds none.
//
// No unit can say from its own text whether somebody else decides a value one
// of them writes, as a force in another unit, foreign code or another driver of
// a net does, or whether two names they use are one storage. So the record of a
// joined process names the processes as they are compiled apart too, and the
// run has them run so on an object where either holds.
//
// A joined process runs where nothing it reads changed, so only one of which
// nobody could tell joins: it does nothing but access storage, as its record of
// what it accesses says, and either is idempotent or itself reads every value
// the joined process waits for. One that is left out counts as outside the
// object for the others, and so does one on a loop, and one writing what no
// scope declares, as a static property of a class.
//
// It reads which processes an object registers, so it follows the split of
// each into a setup and a pass.
auto MergeProcesses(mir::CompilationUnit unit) -> mir::CompilationUnit;

}  // namespace lyra::mir_transform

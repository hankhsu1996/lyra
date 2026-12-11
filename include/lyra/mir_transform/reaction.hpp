#pragma once

#include "lyra/mir/compilation_unit.hpp"

namespace lyra::mir_transform {

// Splits each process body that stops only at the wait closing its loop into
// two plain bodies the run calls: a setup, which builds the wait into storage
// it is handed and answers whether a pass runs at all, and a pass, which runs
// every statement of the loop but the stop, once. The process's object reaches
// both with its type erased, as the run holds it for bodies of every class, and
// the storage of the wait reaches the setup alone: a body whose loop names the
// wait anywhere but at the stop is not split. Each part restores what it is
// handed itself. A body that never stops becomes its own setup, which answers
// that no pass follows. Every registration of such a process hands it to the
// run as a reaction: its object and a constant of the unit naming its parts and
// its rank among the unit's reactions, in an order where a process writing a
// member comes before one reading it, which the run follows where one change
// makes several of the reactions one instance creates runnable.
//
// Any other body the rule does not fit stays a coroutine, which is the same
// program at a higher cost to compile and to run. A class another unit can
// name keeps its bodies as they are.
auto SplitReactions(mir::CompilationUnit unit) -> mir::CompilationUnit;

}  // namespace lyra::mir_transform

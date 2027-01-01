#pragma once

#include "lyra/mir/compilation_unit.hpp"

namespace lyra::mir_transform {

// Splits each process body that stops only at the wait closing its loop into
// two plain bodies the run calls: a setup, which runs the statements before the
// loop and answers whether a pass runs at all, and a pass, which runs every
// statement of the loop but the stop, once. A wait on what the body accesses
// is stated in the constant below for the run to build, and any other the setup
// makes the reaction it is handed wait at, as the body's would; a body left
// with nothing before its loop has no setup. The process's object reaches both
// with its type erased, as the run holds it for bodies of every class, and the
// reaction reaches the setup alone: a body whose loop names the wait anywhere
// but at the stop is not split. Each part restores what it is handed itself. A
// body that never stops becomes its own setup, which answers that no pass
// follows. Every registration of such a process hands it to the run as a
// reaction: its object and a constant of the unit naming its parts.
//
// Any other body the rule does not fit stays a coroutine, which is the same
// program at a higher cost to compile and to run. A class another unit can
// name keeps its bodies as they are.
auto SplitReactions(mir::CompilationUnit unit) -> mir::CompilationUnit;

}  // namespace lyra::mir_transform

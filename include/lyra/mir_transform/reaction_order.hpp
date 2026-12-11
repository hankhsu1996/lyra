#pragma once

#include <cstdint>
#include <optional>
#include <span>
#include <vector>

#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/compilation_unit.hpp"

namespace lyra::mir_transform {

// The rank each of `processes`, bodies of `unit` the run evaluates as
// reactions, takes in the order the run evaluates them in when one change
// makes several of an instance's reactions runnable: a process that writes a
// member comes before one that reads it, wherever the two are on no cycle of
// such writes and reads, and otherwise the order the processes are handed in
// decides. The processes are those of every class of the unit, which holds a
// module's body and the bodies of its generate blocks, so one that reads what
// a generate block writes is ordered against it as one beside it is. A
// process that writes nothing another reads and reads nothing another writes
// is ordered against none of them, and takes no rank; the ranks are numbered
// from zero among those that take one, so there are none or at least two.
// What a body reads and writes is each member of an object of this unit's
// classes it reaches, through the functions of this unit it calls as well. A
// member is told by the class declaring it, so the same member reached on
// another object of that class counts as one, a member holding a drive of a
// net member stands for that net, whose value a write of the drive changes,
// and a call into a body this unit does not hold adds only what it does to
// the object it is entered on. The order decides only which of the processes
// one change makes runnable runs first, so a write or read it misses costs a
// process one more evaluation and changes nothing the program computes.
[[nodiscard]] auto OrderOfReactions(
    const mir::CompilationUnit& unit,
    std::span<const mir::CallableId> processes)
    -> std::vector<std::optional<std::uint32_t>>;

}  // namespace lyra::mir_transform

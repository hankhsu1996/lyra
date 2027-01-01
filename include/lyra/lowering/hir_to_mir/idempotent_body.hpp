#pragma once

#include "lyra/hir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

class ProcessLowerer;

// Whether running the statement `from` of the body `process` lowers once more,
// with nothing it reads changed by anyone else, does nothing a reader of the
// design could see, where the statement does nothing but access storage and
// calls no function of the source. Every value it stores is then the one
// already there, which is no event (LRM 4.3).
//
// That holds where each run stores a variable at most once, and stores none it
// has read before: a run then reads what the run before it read, takes the
// same branches and stores the same values. One that stores a variable twice
// tells of the first value each time it runs:
//
//   y = 0; if (x) y = 1;      1, then 0 and 1 again
//
// A variable each run makes for itself is nobody else's to see. A statement in
// a loop is taken to run more than once.
[[nodiscard]] auto IsIdempotent(const ProcessLowerer& process, hir::StmtId from)
    -> bool;

}  // namespace lyra::lowering::hir_to_mir

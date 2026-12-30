#pragma once

#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/expression_arenas.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/timing.hpp"

namespace lyra::lowering::hir_to_mir {

class ProcessLowerer;

// Whether running the statement `from` of the body `process` lowers does
// nothing beside the accesses `summary` states and what the functions it calls
// do: it ends without stopping, and it prints nothing, draws no random number,
// triggers no event, starts no process, reads no time, and reaches nothing
// through a handle. Run twice with nothing it accesses changed between, it does
// the second time what it did the first. A function it calls states the same of
// itself, so the calls it makes are `summary`'s to follow, and a statement that
// makes a call `summary` leaves out is taken to do more. So is one doing
// whatever else this cannot tell of.
[[nodiscard]] auto OnlyAccessesStorage(
    const ProcessLowerer& process, const hir::AccessSummary& summary,
    hir::StmtId from) -> bool;

// The same of evaluating `expr`, an expression a scope of `unit` holds in
// `code` outside any body.
[[nodiscard]] auto OnlyAccessesStorage(
    const hir::CompilationUnit& unit, const hir::ExpressionArenas& code,
    hir::ExprId expr) -> bool;

}  // namespace lyra::lowering::hir_to_mir

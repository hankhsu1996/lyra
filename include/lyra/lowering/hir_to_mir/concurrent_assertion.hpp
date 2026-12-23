#pragma once

#include <optional>
#include <string>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/lowering/hir_to_mir/clocking_event_processes.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

// Lowers one concurrent assertion the scope declares, which is the statement
// reached at every tick of its leading clock (LRM 16.14.5): what a tick of each
// clock its property reads evaluates of it is written into that clock's
// process among `processes`. An assertion whose attempts all end at the tick
// they begin is a function that process calls; any other keeps its attempts in
// storage that `activate_frame`'s block fills, which nothing about it needs in
// an earlier phase, since what it reads is reached through cells bound in
// Resolve. `statics` are the cells its action block keeps past an activation,
// which `bring_up` brings up.
//
// Answers with the process watching what the assertion tests between ticks
// (LRM 16.12, 16.12.14), where an attempt that outlives its tick has such a
// condition, for the scope to start.
[[nodiscard]] auto LowerConcurrentAssertion(
    StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& activate_frame, ClockingEventProcesses& processes,
    const StorageBringUp& bring_up, const DeclaredScopes& scopes,
    const StaticCellBindings& statics, const hir::ConcurrentAssertionDecl& decl)
    -> diag::Result<std::optional<mir::CallableCode>>;

// The same for a concurrent assertion a procedure of the scope holds as a
// statement, whose attempt matures where an instance the statement queued
// matures rather than at every tick (LRM 16.14.6), so its attempts are always
// kept in storage. `statics` are the procedure's own, which its own lowering
// brings up.
[[nodiscard]] auto LowerProceduralConcurrentAssertion(
    StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& activate_frame, ClockingEventProcesses& processes,
    const DeclaredScopes& scopes, const StaticCellBindings& statics,
    const hir::ProceduralBody& body, const hir::ConcurrentAssertion& assertion)
    -> diag::Result<std::optional<mir::CallableCode>>;

// LRM 16.14.6: reaching the statement queues a pending instance on the running
// process's queue, which matures in the Observed region unless a flush point
// reaches it first, and then makes the closure of the attempt it begins,
// holding the values the statement saved (LRM 16.14.6.1).
auto LowerProceduralConcurrentAssertionStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::ConcurrentAssertion& assertion, source::SpanId span)
    -> diag::Result<mir::Stmt>;

// LRM 16.17: the process waits for one evaluation of the property, which its
// wait advances in the Observed region at each tick of the property's clocks
// from the leading one's next on, and goes on after that region once the
// evaluation succeeds or fails, running the arm the answer selects.
auto LowerExpectStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::ExpectStmt& expect, source::SpanId span)
    -> diag::Result<mir::Stmt>;

}  // namespace lyra::lowering::hir_to_mir

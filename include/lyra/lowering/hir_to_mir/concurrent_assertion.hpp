#pragma once

#include <optional>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/lowering/hir_to_mir/attempts_layout.hpp"
#include "lyra/lowering/hir_to_mir/clocking_event_processes.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/saved_operands.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::hir_to_mir {

// What the attempts of `assertion` are laid out as, `saved` being what each
// instance of one in a procedure saves. Absent where nothing is owed for one:
// no outcome of it runs a statement (LRM 16.14.1), and no match of its
// sequences calls a subroutine (LRM 16.11).
[[nodiscard]] auto AttemptsLayoutOf(
    const hir::CompilationUnit& unit, const hir::ProceduralBody& body,
    const hir::ConcurrentAssertion& assertion,
    std::optional<std::vector<SavedOperand>> saved)
    -> std::optional<AttemptsLayout>;

// Lowers one concurrent assertion the scope declares, which is the statement
// reached at every tick of its leading clock (LRM 16.14.5): a function that the
// process of each clock its property reads, among `processes`, calls or asks
// for at a tick, and which takes the attempts in flight through it. What the
// run's end settles is handed over in `activate_frame`'s block. `statics` are
// the cells the attempts and its action block keep past an activation, which
// `bring_up` brings up.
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

// What the code checking an assertion leaves for others: the process watching
// what it tests between ticks, for the scope to start, and, of an assertion in
// a procedure, the function an instance calls as it matures.
struct AssertionCheckCode {
  std::optional<mir::CallableCode> watcher;
  std::optional<mir::CallableId> matures;
};

// The same for a concurrent assertion a procedure of the scope holds as a
// statement, where an attempt begins for each instance the statement queued
// that has matured rather than at every tick (LRM 16.14.6). `statics` are the
// procedure's own, which its own lowering brings up.
[[nodiscard]] auto LowerProceduralConcurrentAssertion(
    StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& activate_frame, ClockingEventProcesses& processes,
    const DeclaredScopes& scopes, const StaticCellBindings& statics,
    const hir::ProceduralBody& body, const hir::ConcurrentAssertion& assertion,
    source::SpanId span) -> diag::Result<AssertionCheckCode>;

// LRM 16.14.6: reaching the statement queues a pending instance on the running
// process's queue, which matures in the Observed region unless a flush point
// reaches it first, and then has the attempt it begins be one yet to, with the
// values the statement saved (LRM 16.14.6.1).
auto LowerProceduralConcurrentAssertionStmt(
    ProcessLowerer& process, WalkFrame frame,
    const hir::ConcurrentAssertion& assertion) -> diag::Result<mir::Stmt>;

// LRM 16.17: the process waits for one evaluation of the property, which its
// wait advances in the Observed region at each tick of the property's clocks
// from the leading one's next on, and goes on after that region once the
// evaluation succeeds or fails, running the arm the answer selects.
auto LowerExpectStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::ExpectStmt& expect,
    source::SpanId span) -> diag::Result<mir::Stmt>;

}  // namespace lyra::lowering::hir_to_mir

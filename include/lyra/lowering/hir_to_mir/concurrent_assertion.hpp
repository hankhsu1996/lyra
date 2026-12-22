#pragma once

#include <cstdint>
#include <optional>
#include <string>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

// What the design's activation has to do with the callables one concurrent
// assertion lowered to.
struct InstalledConcurrentAssertion {
  // The processes that evaluate the assertion, one for each clock its property
  // reads, the leading one first, which a tick of the clock wakes in the
  // Observed region (LRM 4.4.2.5, 16.5).
  std::vector<mir::CallableId> evaluators;
  // Where the source wrote a `disable iff` or an asynchronous abort, the
  // process watching those conditions between ticks (LRM 16.12, 16.12.14).
  std::optional<mir::CallableId> between_ticks;
  // The property's program, as the machine integers the design carries it in
  // (Annex F).
  std::vector<std::int64_t> program;
  // The cell of the assertion's control (LRM 20.11), which decides whether an
  // attempt begins and which statement its outcome runs.
  StaticCellBinding control;
  // The outcomes the statement gives an action, as the bits its control
  // allows each by: one with a null statement, or with none where nothing
  // stands in for it, runs nothing (LRM 16.14.1).
  std::uint64_t acting_outcomes = 0;
  // The cell holding the assertion's attempts.
  StaticCellBinding attempts;
  // The cell numbering the local variable contexts of every property the
  // assertion's body evaluates (LRM 16.10).
  StaticCellBinding contexts;
};

// Lowers one concurrent assertion the scope declares into its program and the
// callables it takes -- a process for each clock its property reads, at each
// tick of the leading one of which the statement the assertion stands for is
// reached and its attempt matures (LRM 16.14.5, 16.14.6); and where it writes a
// `disable iff` or an asynchronous abort, the process watching those
// conditions -- each declared by the class `ctor_frame` constructs.
// `statics` are the cells its action block keeps past an activation, which
// `bring_up` brings up.
[[nodiscard]] auto LowerConcurrentAssertion(
    StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const StorageBringUp& bring_up, const DeclaredScopes& scopes,
    const StaticCellBindings& statics, const hir::ConcurrentAssertionDecl& decl)
    -> diag::Result<InstalledConcurrentAssertion>;

// Fills the storage where the design activates: the property's program, its
// control, and which outcomes run a statement.
// Nothing about an assertion needs an earlier phase -- what it reads is reached
// through cells bound in Resolve -- and Activate is where the sampling those
// cells answer from is armed.
void AppendConcurrentAssertionInstall(
    const StructuralScopeLowerer& lowerer, const WalkFrame& activate_frame,
    const InstalledConcurrentAssertion& installed);

// Lowers one concurrent assertion a procedure of the scope holds as a statement
// into what the scope keeps for it -- the machinery a declared one takes,
// whose attempt matures where an instance the statement queued matures
// rather than at every tick (LRM 16.14.6) -- each callable declared by the
// class `ctor_frame` constructs. `statics` are the procedure's own, which its
// own lowering brings up.
[[nodiscard]] auto LowerProceduralConcurrentAssertion(
    StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const DeclaredScopes& scopes, const StaticCellBindings& statics,
    const hir::ProceduralBody& body, const hir::ConcurrentAssertion& assertion)
    -> diag::Result<InstalledConcurrentAssertion>;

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

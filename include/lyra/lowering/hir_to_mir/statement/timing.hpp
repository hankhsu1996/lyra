#pragma once

// Lowering of timing-control statements: timed statement `@(...) body` /
// `#N body` / `@e body` / `@* body` (LRM 9.4) and `##n body` (LRM 14.11), the
// `-> e;` and `->> e;` event triggers (LRM 15.5.1), `wait (cond) body` (LRM
// 9.4.3), and a blocking assignment carrying a control (LRM 9.4.5).

#include <cstddef>
#include <functional>
#include <span>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

// The wait an event control is, built into `block` (LRM 9.4.2, 15.5.2). What a
// statement's control and a deferred effect's `delay_or_event_control` share is
// the wait itself; what differs is only what follows it, so both reach these.
//
// A scope's own lowering builds one too: the process that samples a clocking
// event is synthesized there rather than written by anyone (LRM 16.9.3), and
// its clock is the same trigger set an `@(...)` is. So this is templated over
// the pass class for the reason every context-free handler here is -- the two
// build different things and the wait is not one of them.
template <ExprLowerer Lowerer>
auto BuildEventWaitStmt(
    Lowerer& lowerer, WalkFrame frame, mir::Builder block,
    const hir::EventControl& ec) -> diag::Result<mir::Stmt>;

// Whether a wait that settles its own failures may evaluate an event control
// where what it watches changes, which it may where everything the control
// evaluates only reads storage or fails (LRM 4.5, 4.7).
[[nodiscard]] auto ReadsStorageOrFails(
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    const hir::EventControl& ec) -> bool;

// The leaves an event control a change decides watches, each paired with the
// observation of the entry it belongs to, declared in the block `frame` is
// writing: what a wait built from them enrols on. An entry naming an event
// evaluates the event there, so a wait built from leaves of one is built where
// the control is reached.
template <ExprLowerer Lowerer>
auto BuildEventLeaves(
    Lowerer& lowerer, const WalkFrame& frame, const hir::EventControl& ec)
    -> diag::Result<std::vector<ObservedLeaf>>;

// The observation of the value of the part the select `part` names, declared
// in the block `frame` is writing: what a wait sensitive to what it reads
// watches a part through where no write says whether the part changed, a
// change in its value being the event (LRM 9.4.2). It reads the part as the
// tool does, wherever the wait is asked.
template <ExprLowerer Lowerer>
auto DeclarePartObservation(
    Lowerer& lowerer, const WalkFrame& frame, hir::ExprId part)
    -> diag::Result<mir::LocalId>;

// The wait for the next trigger of the event object `event`, a value in
// `block` evaluated where the wait is reached, built into `block` (LRM 15.5.2):
// the wait an event control naming that one event is, for a waiter the
// lowering writes rather than the source.
template <ExprLowerer Lowerer>
auto BuildEventObjectWaitStmt(
    Lowerer& lowerer, WalkFrame frame, mir::Builder block, mir::ExprId event)
    -> diag::Result<mir::Stmt>;

// The value `lower_value` builds in the frame it is handed, evaluated as the
// evaluation that states what it reaches in `report`. Foreign code reads
// SystemVerilog data only through the exported functions it calls (LRM
// 35.5.3), so an exported function called while the evaluation runs reports
// there too; on every way out of the evaluation it stops being the one in
// progress.
[[nodiscard]] auto EvaluatedReporting(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame,
    mir::LocalId report,
    const std::function<diag::Result<mir::ExprId>(const WalkFrame&)>&
        lower_value) -> diag::Result<mir::ExprId>;

// The reports `count` waited evaluations state into, nothing stated yet, and
// the wait `maker` builds on what they reach, which watches nothing until a
// stop has it watch: each declared where `frame` reuses a wait, so a stop
// reached again takes no storage once it has watched the most places it ever
// does, and in `outer` where a statement the source wrote stops once.
struct HeldRecollectingWait {
  std::vector<mir::LocalId> reports;
  HeldWait wait;
};
[[nodiscard]] auto HoldRecollectingWait(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::Builder outer, support::BuiltinFn maker, std::size_t count)
    -> HeldRecollectingWait;

// Appends `body` to `outer`, after which every report of `reports` is emptied
// on every way out, so nothing the last evaluation reached is held past the
// statement that waited on it -- an object it was handed whole among them,
// which a weak reference could otherwise still reach (LRM 8.30).
void AppendLettingReportsGo(
    const mir::CompilationUnit& unit, mir::Builder outer,
    std::span<const mir::LocalId> reports, mir::Block body);

// Stops in `block` at `held`, a wait for a state its body tests, until a change
// of something the last test reached, which leaves the reports empty for the
// test after it.
void AppendStopAtReached(
    UnitLowerer& unit_lowerer, mir::Builder block,
    const HeldRecollectingWait& held);

// LRM 15.5.1: triggering the object the event value `event_id`, in `block`,
// names, which wakes what waits on it.
auto BuildTriggerCallExpr(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId event_id)
    -> mir::Expr;

// LRM 14.11, 14.16: a wait for `trip_count` occurrences of an event, a machine
// integer, counted from this time step's occurrence where it has had one and
// otherwise from the next, a count of none then waiting for that next one; as a
// statement of `frame`'s block. `event` reads the event's value in the block it
// is handed, where it is asked whether it has occurred and again where it is
// waited on.
using EventRead =
    std::function<mir::ExprId(mir::Builder block, const WalkFrame& frame)>;
template <ExprLowerer Lowerer>
auto BuildOccurrencesWaitStmt(
    Lowerer& lowerer, const WalkFrame& frame, mir::ExprId trip_count,
    const EventRead& event) -> diag::Result<mir::Stmt>;

// The wait for `trip_count` occurrences of `event`, a machine integer read
// before the first (LRM 9.4.5), as a statement of `frame`'s block. A count of
// none waits for nothing.
auto BuildRepeatedEventWaitStmt(
    ProcessLowerer& process, const WalkFrame& frame, mir::ExprId trip_count,
    const hir::EventControl& event) -> diag::Result<mir::Stmt>;

auto LowerTimedStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::TimedStmt& t)
    -> diag::Result<mir::Stmt>;

auto LowerDelayedAssignStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::DelayedAssignStmt& a)
    -> diag::Result<mir::Stmt>;

auto LowerEventTriggerStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::EventTriggerStmt& et)
    -> diag::Result<mir::Stmt>;

auto LowerWaitStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::WaitStmt& w)
    -> diag::Result<mir::Stmt>;

auto LowerWaitOrderStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::WaitOrderStmt& w)
    -> diag::Result<mir::Stmt>;

}  // namespace lyra::lowering::hir_to_mir

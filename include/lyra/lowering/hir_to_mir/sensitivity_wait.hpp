#pragma once

#include <functional>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::lowering::hir_to_mir {

class ClosureBuilder;
class ProcessLowerer;
class UnitLowerer;

// What a leaf watching for an event to be triggered watches: the
// synchronization object the event held in the local `handle` names, read
// where the wait is built (LRM 15.5.2, 15.5.5.1).
struct HeldEvent {
  mir::LocalId handle;
};

// A change in the value of the part a leaf watches as the event (LRM 9.4.2),
// for a wait sensitive to what it reads. Being reached says so wherever a
// write reaching the part says whether the part changed, and `reaching` holds
// the observation saying that; elsewhere the leaf watches the part's value
// itself.
struct ChangeOfItsPart {
  mir::LocalId reaching;
};

// One leaf of a wait: the storage watched, or the object an event names, and
// what decides whether reaching it is an event for the wait -- the observation
// of the entry it belongs to, or a change of its part. The leaves watching for
// one event name one observation between them, since what is being watched
// for is one thing.
//
// Where the entry's operand is the part a leaf watches, the edge of that
// part's least significant bit the entry waits for (LRM 9.4.2) is the leaf's
// too, so a write of the part that says what the bit did passes by the leaf
// unless the bit made that edge; any other leaf waits for any change, and the
// observation decides.
struct ObservedLeaf {
  std::variant<hir::StaticPrefix, HeldEvent> watched;
  std::variant<mir::LocalId, ChangeOfItsPart> observation;
  support::EventEdge edge = support::EventEdge::kAnyChange;
};

// What a continuous drive writes, named in the body it is asked for: the
// drive is stated once and written into its Resolve step, its Initialize step
// and its own body, each a body of its own, and named again in the hints the
// drive states of what it writes.
using DriveDestination = std::function<diag::Result<Lvalue>(const WalkFrame&)>;

// Each wait builder below is templated over the lowering the wait is built in
// -- a procedural body's or a scope's own -- except an implicit list's, which
// only a procedure has. Only a leaf that is a route asks it for the scope that
// route is counted from, so a body sitting inside no scope, a class method of
// a package, builds a wait over the leaves it can have.

// The observable storage one leaf names, as the place an operation on the cell
// acts through. A leaf reaches either a cell of this design through its route,
// or the one program-global cell a unit's namespace owns (LRM 26.2); the two
// are told apart here rather than by everything that needs to name what a leaf
// watches.
template <typename Lowerer>
[[nodiscard]] auto BuildObservableCellExpr(
    mir::Builder block, const WalkFrame& frame,
    const mir::CompilationUnit& unit, Lowerer& lowerer,
    const hir::ValueTarget& cell) -> mir::ExprId;

// What an evaluation reaches through `object` -- a class handle, or the running
// method's own object -- to be read through: the same value, stated as reached
// in the report the evaluation states the places it reaches in, where it is
// handed one (LRM 9.4.2). One event source covers every property of an object,
// so the object is what is stated.
[[nodiscard]] auto ReportedObject(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::ExprId object) -> mir::ExprId;

// The same for `pointer`, a pointer to a member an evaluation reaches through a
// virtual interface (LRM 25.9) -- a variable, a net, or a port standing for
// what its connection names -- stated in the report as where a wait on the
// member enrols.
[[nodiscard]] auto ReportedPlace(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::ExprId pointer) -> mir::ExprId;

// Whether the local `report` holds a report at all, as a machine boolean added
// to `block`'s expressions: a body is handed one by an evaluation that states
// what it reaches and by a constant function call, and null by any other call.
[[nodiscard]] auto BuildReportHanded(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId report)
    -> mir::ExprId;

// The report a call or a construction made in the block `frame` is writing
// hands on, as an argument added to that block: the one the evaluation being
// lowered states what it reaches in; for a constant function call (LRM
// 13.4.3), a new one where the design is elaborated and the one handed on
// within such a call; and null where there is none.
[[nodiscard]] auto BuildReportHandedOn(
    const mir::CompilationUnit& unit, const WalkFrame& frame) -> mir::ExprId;

// The frame `closure`'s body is lowered in, where the closure runs within the
// evaluation `context` of the body `outer` is writing -- a wait's evaluation,
// or the one a call taking a `with` clause is part of -- so each call it makes
// hands on the report that evaluation hands on. Where that report is a local
// of `outer`'s body, the closure captures the pointer and hands on its own
// copy.
[[nodiscard]] auto ClosureFrameWithin(
    UnitLowerer& unit_lowerer, const WalkFrame& outer, ClosureBuilder& closure,
    const EvaluationContext& context) -> WalkFrame;

// States each of `cells` as read in the report `report` holds a pointer to,
// appending to the block `frame` is writing.
template <typename Lowerer>
auto ReportCells(
    Lowerer& lowerer, const WalkFrame& frame, mir::LocalId report,
    std::span<const hir::StaticPrefix> cells) -> diag::Result<void>;

// States into the report `report` holds a pointer to what an implicit list
// takes of `accesses` (LRM 9.2.2.2.1), appending to the block `frame` is
// writing: each cell and the bits read of it, with the watch of the part's
// value where no write says whether the part changed, each cell and the bits
// written of it, each static declared, and each call, made so it states its
// own into the same report without running.
template <typename Lowerer>
auto ReportAccesses(
    Lowerer& lowerer, const WalkFrame& frame, const hir::Accesses& accesses,
    mir::LocalId report) -> diag::Result<void>;

// The same for what a body writes as it runs, and nothing else: each part a
// write landing as the body runs reaches, all of it or somewhere inside, and
// each call, made so it states its own into the same report without running.
// A nonblocking assignment's update lands in a region of its own (LRM
// 4.4.2.4), and is not stated.
template <typename Lowerer>
auto ReportWritten(
    Lowerer& lowerer, const WalkFrame& frame, const hir::Accesses& accesses,
    mir::LocalId report) -> diag::Result<void>;

// `entry(arguments)` acting on the report `report` holds a pointer to,
// answering `type`, added to `block`'s expressions.
[[nodiscard]] auto BuildReportCall(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId report,
    support::BuiltinFn entry, std::vector<mir::ExprId> arguments,
    mir::TypeId type) -> mir::ExprId;

// A report the library entry `factory` makes, nothing stated yet, held where
// `frame` is writing for as long as the block it writes, and a local holding a
// pointer to it, which is what is stated into and what a wait takes.
[[nodiscard]] auto DeclareReport(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    support::BuiltinFn factory) -> mir::LocalId;

// Materialises an observation into a local of `block`, so every leaf watching
// for one event names one value rather than one each. `entry` says which of the
// four forms (LRM 9.4.2, 9.4.2.3, 15.5) it is, because an absent half has no
// value that could stand in for it.
[[nodiscard]] auto DeclareObservation(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::Builder block, support::BuiltinFn entry,
    std::vector<mir::ExprId> arguments) -> mir::LocalId;

// Every construct that waits for something to happen on storage converges on
// one wait holding one trigger per leaf -- `@*` (LRM 9.4.2.2), `@(...)` (LRM
// 9.4.2), `@e` (LRM 15.5.2), an implicit list (LRM 9.2.2.2.1), and a
// continuous assignment (LRM 4.9.1) -- differing in what decides that reaching
// a leaf is an event for them, in whether a change the waiting process makes
// itself counts, and in whether each write is an event for them or only the
// net change an interval leaves, and built so a stop reached again
// stops at the same wait.

// The block a wait built from nothing the body declares is built in to be
// reused by the stop `stop_block` is writing: the block holding the innermost
// loop around that stop, so each pass stops at the one wait, or the top of a
// body the lowering wrote, which is its own loop. None where a statement the
// source wrote stops outside any loop, since a wait stopped at once costs the
// same wherever it is built and stands only while it is used.
[[nodiscard]] auto ReusedWaitBlock(
    const WalkFrame& frame, mir::Builder stop_block)
    -> std::optional<mir::Builder>;

// The same for a wait where `cells` are what it watches, `evaluated` the
// expressions of `exprs` its observations evaluate where a change happens,
// and `evaluates_where_reached` whether it evaluates anything once, where it
// is reached. None, besides, where anything it watches or evaluates at a
// change names something the body declares, which exists only from its
// declaration on (LRM 6.21); and where it evaluates anything where it is
// reached, which it does each time it is.
[[nodiscard]] auto WaitReuseBlock(
    const WalkFrame& frame, mir::Builder stop_block,
    std::span<const hir::StaticPrefix> cells,
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    std::span<const hir::ExprId> evaluated, bool evaluates_where_reached)
    -> std::optional<mir::Builder>;

// A wait and the stop at it, `build` being handed the block the wait is built
// in and the block the stop stands in. Where the wait is not reused both are a
// block of their own in `stop_block`, which ends the wait where the stop ends.
template <typename BuildStop>
auto BuildStopAtWait(
    const WalkFrame& frame, mir::Builder stop_block,
    std::span<const hir::StaticPrefix> cells,
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    std::span<const hir::ExprId> evaluated, bool evaluates_where_reached,
    BuildStop build) -> diag::Result<mir::Stmt> {
  if (const std::optional<mir::Builder> reuse = WaitReuseBlock(
          frame, stop_block, cells, exprs, evaluated,
          evaluates_where_reached)) {
    return build(*reuse, stop_block);
  }
  mir::Block own;
  mir::Builder inside = stop_block.Into(own);
  diag::Result<mir::Stmt> stop = build(inside, inside);
  if (!stop) {
    return stop;
  }
  inside.AppendStmt(*std::move(stop));
  return mir::Stmt{
      .label = std::nullopt,
      .data = mir::BlockStmt{.scope = stop_block.AddScope(std::move(own))}};
}

// One trigger per leaf, as the machine array a wait is built on, built in
// `target_block`. A leaf watching part of its cell names the part by the
// select the source wrote, whose indices are constants and are lowered here;
// `lowerer` is the lowering that owns those expressions.
template <typename Lowerer>
auto BuildTriggerArray(
    mir::Builder target_block, const WalkFrame& frame, Lowerer& lowerer,
    std::span<const ObservedLeaf> leaves) -> diag::Result<mir::ExprId>;

// The wait on `leaves` and the stop at it: reaching a leaf is a candidacy, and
// the leaf's observation says whether it is an event. The wait is built in
// `storage_block`, which already declares the leaves' observations, and the
// returned stop at it is for `stop_block`.
template <typename Lowerer>
auto BuildWaitOnStmt(
    mir::Builder storage_block, mir::Builder stop_block, const WalkFrame& frame,
    Lowerer& lowerer, std::span<const ObservedLeaf> leaves)
    -> diag::Result<mir::Stmt>;

// The leaves of a wait sensitive to the variables `sensitivity` names, where a
// change to any of them is the event: each is decided by a change of its part,
// and those that being reached decides share one observation saying so,
// declared in `block`.
[[nodiscard]] auto BuildValueChangeLeaves(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::Builder block, std::span<const hir::StaticPrefix> sensitivity)
    -> std::vector<ObservedLeaf>;

// The trigger a wait for a change of the whole of `watched` enrols, built in
// `block`, which is also what a value dump learns of a change by where the
// wait would.
template <typename Lowerer>
auto BuildValueChangeTrigger(
    mir::Builder block, const WalkFrame& frame, Lowerer& lowerer,
    const hir::PrefixCell& watched) -> diag::Result<mir::ExprId>;

// The trigger a wait for a change of the whole of the variable, net or
// reference whose place is `storage` enrols, built in `block`, which a reader
// reaching the design by name subscribes to.
[[nodiscard]] auto BuildStorageChangeTrigger(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::Builder block, mir::ExprId storage) -> mir::ExprId;

// The wait of an `@*`, and of anything else that waits as an event control
// does, on the variables `sensitivity_list` names, where a change to any of
// them once its process waits there is the event (LRM 9.4.2, 9.4.2.2). The
// stop is for `stop_block`.
template <typename Lowerer>
auto BuildValueChangeWaitStmt(
    mir::Builder stop_block, const WalkFrame& frame, Lowerer& lowerer,
    std::span<const hir::StaticPrefix> sensitivity_list)
    -> diag::Result<mir::Stmt>;

// The wait of a continuous assignment or a procedural continuous assignment on
// the source elements of its expression (LRM 10.3.2, 10.6). The process is
// sensitive to them whenever it executes, its own update included (LRM 4.9.1,
// 4.9.2), so the wait is the runtime's continuous one; otherwise it is built
// and stopped at as a timing control's is.
template <typename Lowerer>
auto BuildContinuousWaitStmt(
    mir::Builder stop_block, const WalkFrame& frame, Lowerer& lowerer,
    std::span<const hir::StaticPrefix> sensitivity_list)
    -> diag::Result<mir::Stmt>;

// The wait on an implicit list, collected once into a report ahead of the
// procedure's first run (LRM 9.2.2.2.1): everything `accesses` names is
// recorded, each call reporting what its function reads, writes and declares
// without running, the report is settled as the list, and the wait is built on
// it. Every statement lands in the block `frame` is writing; the answer is the
// wait as the body holds it.
auto HoldImplicitList(
    const WalkFrame& frame, ProcessLowerer& lowerer,
    const hir::Accesses& accesses) -> diag::Result<HeldWait>;

// States into the report `report` holds a pointer to what a continuous drive
// writes as it runs: the places `destination` names and nothing else, each as
// much as its path names, appending to the block `frame` is writing. A place
// on an object is no variable or net a process reads by name, and is not
// stated.
auto ReportDriveWritten(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const DriveDestination& destination, mir::LocalId report)
    -> diag::Result<void>;

}  // namespace lyra::lowering::hir_to_mir

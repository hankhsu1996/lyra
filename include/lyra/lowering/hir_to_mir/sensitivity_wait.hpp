#pragma once

#include <expected>
#include <functional>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/loop_preheader.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::lowering::hir_to_mir {

class AccessSummaryBuilder;
class ClosureBuilder;
class ExprLowerer;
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
// Where a write of the part a leaf watches tells the entry's event by itself,
// the edge of that part's least significant bit the entry waits for (LRM
// 9.4.2) is the leaf's too, so a write passes by the leaf unless the bit made
// that edge; any other leaf waits for any change, and the observation decides.
struct ObservedLeaf {
  std::variant<hir::StaticPrefix, HeldEvent> watched;
  std::variant<mir::LocalId, ChangeOfItsPart> observation;
  support::EventEdge edge = support::EventEdge::kAnyChange;
};

// What a continuous drive writes, named in the body it is asked for: the
// drive is stated once and written into its Resolve step, its Initialize step
// and its own body, each a body of its own.
using DriveDestination = std::function<diag::Result<Lvalue>(const WalkFrame&)>;

// The whole of each storage a drive's destination lies in, for a destination
// no expression names: a cell the lowering keeps for a port whose member owns
// none.
struct WholeDestination {};

// The parts a continuous drive writes, as the record of what it writes states
// them: those its target's text names, or the whole of its destination.
using DriveWrites =
    std::variant<std::span<const hir::StaticPrefix>, WholeDestination>;

// Only a leaf that is a route asks the lowering a wait is built in for the
// scope that route is counted from, so a body sitting inside no scope, a class
// method of a package, builds a wait over the leaves it can have.

// The observable storage one leaf names, as the place an operation on the cell
// acts through. A leaf reaches either a cell of this design through its route,
// or the one program-global cell a unit's namespace owns (LRM 26.2); the two
// are told apart here rather than by everything that needs to name what a leaf
// watches.
[[nodiscard]] auto BuildObservableCellExpr(
    mir::Builder block, const WalkFrame& frame, ExprLowerer& lowerer,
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
// virtual interface (LRM 25.9) -- a variable, a net, or a member standing for
// what it names -- stated in the report as where a wait on the member enrols.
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
void ReportCells(
    ExprLowerer& lowerer, const WalkFrame& frame, mir::LocalId report,
    std::span<const hir::StaticPrefix> cells);

// States in `record` each of `cells` as a part the body reads, lowered in the
// record's frame, with the watch of its value where no write says whether the
// part changed.
auto StateReads(
    ExprLowerer& lowerer, AccessSummaryBuilder& record,
    std::span<const hir::StaticPrefix> cells) -> diag::Result<void>;

// States in `record` everything `summary` names of a body (LRM 9.2.2.2.1),
// each lowered in the record's frame: each part read; each static declared;
// each part written, landing as the body runs or in the region nonblocking
// updates land in (LRM 4.4.2.4); and each body a call enters, which the record
// follows without running it. A body whose reads cannot be stated says why,
// and states nothing else.
auto StateSummary(
    ExprLowerer& lowerer, AccessSummaryBuilder& record,
    const hir::AccessSummary& summary) -> diag::Result<void>;

// States in the report `report` holds a pointer to what the text of a body
// reads: the body whose record `summary` is the address of, run on the object
// `on` points at, or on none.
void StateCellsRead(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId report,
    mir::ExprId summary, std::optional<mir::ExprId> on);

// `entry(arguments)` acting on the report `report` holds a pointer to,
// answering `type`, added to `block`'s expressions.
[[nodiscard]] auto BuildReportCall(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId report,
    support::BuiltinFn entry, std::vector<mir::ExprId> arguments,
    mir::TypeId type) -> mir::ExprId;

// The report of a waited evaluation (LRM 9.4.2), nothing stated yet, held
// where `frame` is writing for as long as the block it writes, and a local
// holding a pointer to it, which is what is stated into and what a wait takes.
[[nodiscard]] auto DeclareReport(
    const mir::CompilationUnit& unit, const WalkFrame& frame) -> mir::LocalId;

// Materialises an observation into a local of `block`, so every leaf watching
// for one event names one value rather than one each. `entry` says which of the
// forms (LRM 9.4.2, 9.4.2.3, 15.5) it is, because an absent half has no value
// that could stand in for it.
[[nodiscard]] auto DeclareObservation(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::Builder block, support::BuiltinFn entry,
    std::vector<mir::ExprId> arguments) -> mir::LocalId;

// A wait the text states leaf by leaf is one wait holding one trigger per leaf
// -- `@*` (LRM 9.4.2.2), `@(...)` (LRM 9.4.2), `@e` (LRM 15.5.2), and a
// procedural continuous assignment (LRM 4.9.2) -- differing in what decides
// that reaching a leaf is an event for them and in whether a change the waiting
// process makes itself counts, and built so a stop reached again stops at the
// same wait. An implicit list (LRM 9.2.2.2.1) and a continuous assignment (LRM
// 4.9.1) wait for what the record of their body says it accesses, and the
// library makes those leaves.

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
// expressions of `exprs`, of a body of `unit`, its observations evaluate where
// a change happens, and `evaluates_where_reached` whether it evaluates anything
// once, where it is reached. None, besides, where anything it watches or
// evaluates at a change names something the body declares, which exists only
// from its declaration on (LRM 6.21); and where it evaluates anything where it
// is reached, which it does each time it is.
[[nodiscard]] auto WaitReuseBlock(
    const WalkFrame& frame, mir::Builder stop_block,
    std::span<const hir::StaticPrefix> cells, const hir::CompilationUnit& unit,
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    std::span<const hir::ExprId> evaluated, bool evaluates_where_reached)
    -> std::optional<mir::Builder>;

// A wait, which `build` builds in the block it is handed, and the stop at it,
// which `stop_at` builds in the block it is handed. Where the wait is not
// reused both are in a block of their own in `stop_block`, which ends the wait
// where the stop ends. `told` is what the wait is for where writes alone tell
// it, and the stops of one loop for the same share the wait the first of them
// builds.
template <typename BuildWait, typename BuildStop>
auto BuildStopAtWait(
    const WalkFrame& frame, mir::Builder stop_block,
    std::span<const hir::StaticPrefix> cells, const hir::CompilationUnit& unit,
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    std::span<const hir::ExprId> evaluated, bool evaluates_where_reached,
    std::optional<ToldWait> told, BuildWait build, BuildStop stop_at)
    -> diag::Result<mir::Stmt> {
  if (const std::optional<mir::Builder> reuse = WaitReuseBlock(
          frame, stop_block, cells, unit, exprs, evaluated,
          evaluates_where_reached)) {
    LoopPreheader* const preheader = frame.loop_preheader;
    if (told.has_value() && preheader != nullptr) {
      if (const std::optional<HeldWait> shared =
              preheader->WaitBuiltFor(*told)) {
        return stop_at(stop_block, *shared);
      }
    }
    const diag::Result<HeldWait> wait = build(*reuse);
    if (!wait) {
      return std::unexpected(wait.error());
    }
    if (told.has_value() && preheader != nullptr) {
      preheader->AddWait(*std::move(told), *wait);
    }
    return stop_at(stop_block, *wait);
  }
  mir::Block own;
  mir::Builder inside = stop_block.Into(own);
  const diag::Result<HeldWait> wait = build(inside);
  if (!wait) {
    return std::unexpected(wait.error());
  }
  diag::Result<mir::Stmt> stop = stop_at(inside, *wait);
  if (!stop) {
    return stop;
  }
  inside.AppendStmt(*std::move(stop));
  return mir::Stmt{
      .data = mir::BlockStmt{.scope = stop_block.AddScope(std::move(own))}};
}

// One trigger per leaf, as the machine array a wait is built on, built in
// `target_block`. A leaf watching part of its cell names the part by the
// select the source wrote, whose indices are constants and are lowered here;
// `lowerer` is the lowering that owns those expressions.
auto BuildTriggerArray(
    mir::Builder target_block, const WalkFrame& frame, ExprLowerer& lowerer,
    std::span<const ObservedLeaf> leaves) -> diag::Result<mir::ExprId>;

// The wait the runtime's `entry` builds on `leaves`, in `block`, which already
// declares the leaves' observations.
auto BuildLeafWait(
    support::BuiltinFn entry, mir::Builder block, const WalkFrame& frame,
    ExprLowerer& lowerer, std::span<const ObservedLeaf> leaves)
    -> diag::Result<HeldWait>;

// The wait `entry` builds for a change of any of `cells`, as what the stops of
// one loop share it by; none where a write of one of them does not say by
// itself whether the part changed.
[[nodiscard]] auto ToldWaitOnAnyChange(
    support::BuiltinFn entry, std::span<const hir::StaticPrefix> cells)
    -> std::optional<ToldWait>;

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
auto BuildValueChangeTrigger(
    mir::Builder block, const WalkFrame& frame, ExprLowerer& lowerer,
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
auto BuildValueChangeWaitStmt(
    mir::Builder stop_block, const WalkFrame& frame, ExprLowerer& lowerer,
    std::span<const hir::StaticPrefix> sensitivity_list)
    -> diag::Result<mir::Stmt>;

// The wait of a procedural continuous assignment on the source elements of its
// expression (LRM 10.6). The process is sensitive to them whenever it executes,
// its own update included (LRM 4.9.2), so the wait is the runtime's continuous
// one; otherwise it is built and stopped at as a timing control's is.
auto BuildContinuousWaitStmt(
    mir::Builder stop_block, const WalkFrame& frame, ExprLowerer& lowerer,
    std::span<const hir::StaticPrefix> sensitivity_list)
    -> diag::Result<mir::Stmt>;

// The wait on a procedure's implicit list, collected once, ahead of its first
// run (LRM 9.2.2.2.1), from what the record `summary` states the procedure
// accesses, on its own object. It is built in the block `frame` is writing; the
// answer is the wait as the body holds it.
auto HoldImplicitList(
    const WalkFrame& frame, const ExprLowerer& lowerer, mir::ConstantId summary)
    -> HeldWait;

// The same for a continuous assignment, on what `summary` states it reads (LRM
// 10.3.2): it is sensitive to that whenever it executes, its own update
// included (LRM 4.9.1).
auto HoldContinuousWait(
    const WalkFrame& frame, const mir::CompilationUnit& unit,
    mir::ConstantId summary) -> HeldWait;

// States in `record` what a continuous drive of `lowerer`'s scope writes as it
// runs, `writes`, and nothing else, each part all of it: where that is the
// whole of the destination, the storage each place `destination` names lies
// in, lowered in the record's frame. A place on an object is no variable or
// net a process reads by name, and is not stated.
auto StateDriveWritten(
    ExprLowerer& lowerer, AccessSummaryBuilder& record,
    const DriveDestination& destination, const DriveWrites& writes)
    -> diag::Result<void>;

}  // namespace lyra::lowering::hir_to_mir

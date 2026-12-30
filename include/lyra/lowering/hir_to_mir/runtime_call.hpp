#pragma once

#include <cstdint>
#include <functional>
#include <string>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/time.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::mir {
struct CompilationUnit;
struct Block;
}  // namespace lyra::mir

namespace lyra::lowering::hir_to_mir {

// Appends a statement calling `entry`, a runtime entry that answers nothing,
// over `operands`, everything it takes but the running simulation, already
// interned into `block`. Both ends of an extent are one of these -- what
// entering it does, and what leaving it gives back.
void AppendRuntimeEffectStmt(
    const UnitLowerer& unit_lowerer, mir::Builder block,
    support::BuiltinFn entry, std::vector<mir::ExprId> operands);

// Wraps `body`, which gives static variables their declared values, in the
// extent such an assignment runs in: before any procedure starts (LRM 10.5),
// so a randomization call inside it draws from an initialization RNG rather
// than from any process's (LRM 18.14.1). For a declaration an instance holds
// -- a class's static property included -- that is the RNG of the instance
// `init_frame` stands in: the scope itself unless it is a generate scope,
// which keeps no seeds of its own, reached over the distance the frame knows.
void WrapInScopeStaticInitExtent(
    const UnitLowerer& unit_lowerer, const WalkFrame& init_frame,
    mir::Block& body);

// The same for a declaration a namespace holds (LRM 26.2), a static property of
// a class declared there included, whichever unit holds the class. A namespace
// is not instantiated, so its RNG is the one the run holds under its name.
void WrapInNamespaceStaticInitExtent(
    const UnitLowerer& unit_lowerer, mir::Block& body);

// What a statement that schedules past its function's return -- a nonblocking
// assignment or event trigger in every form, a fork-join_none -- asks first,
// appended to `frame`'s block where the body runs as a function call. The
// thread making the call has to have been created by an initial or always
// procedure, or a fork of one (LRM 13.4.4). Where the body is not a function
// call the statement schedules for the thread itself, and nothing is asked.
void AppendScheduleAfterReturnRequirement(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame);

// Makes `closure`, a deferred body that evaluates what the source wrote once
// its region runs it, run there on no thread (LRM 18.14): the context it runs
// in is taken in `outer_frame`'s block, where the body is made, and captured,
// and the body opens by entering it. Called before anything else is added to
// the body.
void RunDeferredBodyOnNoThread(
    UnitLowerer& unit_lowerer, const WalkFrame& outer_frame,
    ClosureBuilder& closure);

// A wait a body holds: the local holding it, and the type of the wait, which
// is the class of the construct that built it.
struct HeldWait {
  mir::LocalId local;
  mir::TypeId type;
};

// The stop at the wait `wait`, in `block`. Every timing control (LRM 9.4) and
// a foreign task's call (LRM 35.5.2) is a wait the body holds and a stop at
// it, wherever the wait was built.
[[nodiscard]] auto BuildParkStmt(
    const UnitLowerer& unit_lowerer, mir::Builder block, HeldWait wait)
    -> mir::Stmt;

// A wait built at its stop, because what it waits for is known only there --
// a delay's amount, a fork's branches, an evaluation's reports -- and the stop
// at it: `built` answers the wait, which is held in a local of the block
// `frame` is writing, and the returned stop is for that same block, after it.
[[nodiscard]] auto BuildStopStmt(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ExprId built)
    -> mir::Stmt;

// Builds the statement enabling a task amounts to where nothing reads what it
// completes with: awaiting the execution `execution` evaluates to (LRM 13.3).
[[nodiscard]] auto BuildAwaitStmt(
    const UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId execution)
    -> mir::Stmt;

// Materializes compile-time text the tool composed, which holds no zero byte,
// as a `value::String` operand and interns it: a string literal is a raw C
// string in the target, so a construction of the SV `string` type wraps it to
// satisfy a runtime entry's string parameter.
[[nodiscard]] auto BuildStringValueExpr(
    const mir::CompilationUnit& unit, mir::Builder block, std::string text)
    -> mir::ExprId;

// The same text as text rather than a string value, built from the characters
// of a literal and how many there are, so a zero one stays one (LRM 5.9.1):
// what a write, a report and a scan read. The text of a report the tool writes
// itself is built here. Returned detached; the literal and its length are
// interned into `block` as children.
[[nodiscard]] auto BuildTextExpr(
    const mir::CompilationUnit& unit, mir::Builder block, std::string text)
    -> mir::Expr;

// The two entries one use of a delay amount is made by, of which the amount's
// own type picks one (LRM 9.4.1): an integral amount counts whole time units
// and gives its unknown and negative values meanings of their own, while a
// real one may name a fraction of a unit.
struct DelayEntries {
  support::BuiltinFn integral;
  support::BuiltinFn real;
};

// The entry a delay amount is read by, and what that entry is handed of it:
// the amount, then the unit and precision powers of the time scope it is
// written in.
struct DelayRead {
  support::BuiltinFn entry{};
  std::vector<mir::ExprId> operands;
};

// How `amount`, written in a scope of `resolution`, is read by whichever of
// `entries` its type picks: an integral amount as written, and a real one at
// `real`, into which a `shortreal` widens, since the two differ only in host
// precision (LRM 6.12.1). The amount crosses unscaled with the scope's powers,
// because LRM 9.4.1 reads a delay expression's own value before any scaling.
[[nodiscard]] auto ReadDelayAmount(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId amount,
    TimeResolution resolution, DelayEntries entries) -> DelayRead;

// The steps of `resolution`'s precision the delay amount `amount` is, a
// machine integer, read and rounded as a delay control's amount is (LRM 9.4.1,
// 3.14.1).
[[nodiscard]] auto BuildDelayTicks(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId amount,
    TimeResolution resolution) -> mir::ExprId;

// Builds the file-IO broker expression `CurrentRuntime().Files()`: a
// `Files` method call on the engine handle, typed as the unit's `files`
// builtin. Returns the outer call detached; the caller interns it. The
// inner runtime call is interned into `block` as a child. LRM 21.3
// file-IO ops and LRM 21.2.1 / 21.3.1 sink writes thread the resulting
// handle as the receiver of their FileTable methods.
[[nodiscard]] auto BuildFilesCallExpr(
    const UnitLowerer& unit_lowerer, mir::Builder block) -> mir::Expr;

// Builds the write of `text`, a string or text already interned into `block`,
// to standard output as one line, the sink and the line ending `$display`
// writes (LRM 21.2.1). Returns the void call detached; the descriptor and the
// file-IO broker it is written through are interned into `block` as children.
[[nodiscard]] auto BuildStdoutLineCallExpr(
    const UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId text)
    -> mir::Expr;

// Builds `CurrentRuntime().<entry>(arguments...)`, the keeper of deferred
// effects `entry` answers, which a closure kept there is emplaced into. Returns
// the call detached; the engine handle is interned into `block` as a child.
[[nodiscard]] auto BuildRegionEffectsCallExpr(
    const UnitLowerer& unit_lowerer, mir::Builder block,
    support::BuiltinFn entry, std::vector<mir::ExprId> arguments = {})
    -> mir::Expr;

// Appends to the block `frame` builds into the statement leaving what `lower`
// writes for the region whose effects `effects` answers, where it runs on no
// thread.
[[nodiscard]] auto KeepForRegion(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    support::BuiltinFn effects,
    const std::function<diag::Result<void>(const WalkFrame&)>& lower)
    -> diag::Result<void>;

// Builds the diagnostic broker expression `CurrentRuntime().Diagnostic()`:
// a `Diagnostic` method call on the engine handle, typed as the unit's
// `diagnostic` builtin. Returns the call detached; the caller interns it. The
// engine handle is interned into `block` as a child.
// LRM 20.10 `$info` / `$warning` / `$error` thread the resulting handle as
// the receiver of their severity-fixed report methods, and so does the report
// a tool issues on its own behalf.
[[nodiscard]] auto BuildDiagnosticCallExpr(
    const mir::CompilationUnit& unit, mir::Builder block) -> mir::Expr;

// The hierarchical name of the instance `frame` stands in, followed by
// `below`, the part of a name below that instance which its text fixes (LRM
// 23.6). One compiled body serves every instance, so the instance's own name
// is the instance's to answer, at run time. Built in the block `frame` builds
// into.
[[nodiscard]] auto BuildNameBelowInstanceExpr(
    const mir::CompilationUnit& unit, const WalkFrame& frame, std::string below)
    -> mir::ExprId;

// The name of the class specialization the body `frame` writes runs as, which
// its run-time class answers, followed by `below`, the part of a name below it
// which its text fixes. Built in the block `frame` builds into.
[[nodiscard]] auto BuildNameBelowRunTimeClassExpr(
    const mir::CompilationUnit& unit, const WalkFrame& frame, std::string below)
    -> mir::ExprId;

// `BuildNameBelowInstanceExpr` for the instance object `instance` points to,
// built in `block`.
[[nodiscard]] auto BuildNameBelowInstanceExpr(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId instance,
    std::string below) -> mir::ExprId;

// The string LRM 21.2.1.5 `%m` names, and LRM 20.10 has a severity task's
// report name: the hierarchical name of the scope `frame` lowers in -- the
// innermost named block around it when there is one (LRM 9.3.5), a task or
// function when it sits in one (LRM 23.9), and the body's own scope otherwise.
// A class specialization the program states answers its own name, at run time
// too. Where neither holds the declaration -- a package, `$unit`, any other
// class declared in either -- the whole name is a constant. A deferred caller
// ($strobe, an NBA) reaches the instance the way it reaches the rest of its
// operands, so a delayed fire still reads the issuing scope's name. Built in
// the block `frame` builds into.
[[nodiscard]] auto BuildHierarchicalNameExpr(
    const mir::CompilationUnit& unit, const WalkFrame& frame) -> mir::ExprId;

// The call a severity task makes of the diagnostic broker through `entries`
// (LRM 20.10): the text already formatted, and, in the design's own code, the
// name of the scope the call is written in, built in the block `frame` builds
// into. In the tool's own text it is a report of the tool's. Where the report
// is placed is where the call is written, which every call of an entry that
// reports is handed. Returned detached, because the severity that ends the run
// has a statement of its own to follow it.
[[nodiscard]] auto BuildReportCallExpr(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    support::ReportEntries entries, mir::ExprId diagnostic_id,
    mir::ExprId text_id) -> mir::Expr;

// The call a report of the tool's makes of the diagnostic broker through
// `entries`, with its text already formatted: a check the tool makes inline, or
// a severity task in the tool's own text.
[[nodiscard]] auto BuildToolReportCallExpr(
    const mir::CompilationUnit& unit, support::ReportEntries entries,
    mir::ExprId diagnostic_id, mir::ExprId text_id) -> mir::Expr;

// Appends to the block `frame` builds into the statement calling a severity
// task with fixed words, as an assertion with no action block of its own calls
// `$error` (LRM 16.3).
void AppendSeverityTaskStmt(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    support::ReportEntries entries, base::DiagMessage text);

// Appends to the block `frame` builds into the statement reporting, in fixed
// words, a check the tool makes inline: an assignment a destination's type did
// not admit, a task no connected module defines.
void AppendToolReportStmt(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    support::ReportEntries entries, base::DiagMessage text);

// The engine's `$timeformat` state, which `%t` writes and reads against (LRM
// 20.4.3, 21.2.1.3, 21.3.4.3), interned into `block`.
[[nodiscard]] auto BuildTimeFormatExpr(
    const mir::CompilationUnit& unit, mir::Builder block) -> mir::ExprId;

// What a format yields of the text it writes: the text, every character of it,
// of which a destination takes what it keeps by a conversion (LRM 21.3.3,
// 5.9); or the string that text makes, every NUL dropped (LRM 6.16), made where
// the text is written.
enum class FormattedAs : std::uint8_t { kText, kString };

// Builds the format expression `value::Format(items, runtime.TimeFormat())`,
// or its `FormatAsString` where `as` asks for the string: a value-layer free
// call over the print-item array, taking the engine's `$timeformat` state as an
// explicit operand. The `TimeFormat` reader call and the engine handle it reads
// are interned into `block` as children; the outer call is returned detached
// for the caller to intern. LRM 20.4.3 / 21.2.1: the `$display`, `$info`, and
// `$sformat` families and the deferred-check cascade all format through this
// one path.
[[nodiscard]] auto BuildFormatCallExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId items_array, FormattedAs as) -> mir::Expr;

}  // namespace lyra::lowering::hir_to_mir

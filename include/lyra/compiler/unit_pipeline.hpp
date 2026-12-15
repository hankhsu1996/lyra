#pragma once

#include <functional>
#include <optional>

#include "lyra/diag/sink.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/process_hints.hpp"

namespace lyra::compiler {

// Models one body semantically. It reads only this unit and the
// shared frontend, never another unit's lowered artifacts, so units may be
// lowered in any order and in parallel. Whether the unit's instances exist as
// objects selects the lowering: a unit that roots one composes a top class,
// one that names only declarations composes a namespace of callables. The
// model is rewritten as `passes` asks before anything reads it. What it states
// follows what the unit's text means and never where that text lies, so it
// reads no position of the source. Nothing comes back where the unit holds what
// is not yet supported, and every such construct the lowering reached is
// reported into `sink`, at the unit's own pieces of source.
auto LowerUnitToSemantic(
    const hir::CompilationUnit& unit,
    support::CombinationalUpdates combinational_updates,
    support::ProcessHints process_hints,
    const mir_transform::PassOptions& passes, diag::DiagnosticSink& sink)
    -> std::optional<mir::CompilationUnit>;

// Tells a run that records itself what `unit` holds as a semantic model. A
// unit modelled from its HIR is told of where it is modelled; the one composed
// for the whole design is modelled from no unit of the design, so whoever
// composes it tells of it.
void RecordSemanticForm(const mir::CompilationUnit& unit);

// The body answering `source` for `unit`, rewritten as `passes` asks, where
// the type has one.
auto BuiltTypeOperationBody(
    const mir::CompilationUnit& unit, const mir::TypeOperationTarget& source,
    const mir_transform::PassOptions& passes)
    -> std::optional<mir::CallableCode>;

// What a target finds a unit uses of the operations of types no declaration
// states them for, read off LIR as the unit grows: each call answers what the
// unit gained since the last. Which of them a realization needs is the target's
// to say, so the pipeline is handed this, as rustc's driver is handed its
// `CodegenBackend`, and names no target.
using TypeOperationCollection =
    std::function<lir::UsedTypeOperations(const lir::CompilationUnit&)>;

// Takes one unit from its semantic model into the form a session loads or a
// target compiles. Every unit has one, a namespace included: a package's
// variable initializers and its subroutines are code like any other. What the
// unit's bodies come to need of types no declaration states operations for is
// built here, rewritten as `passes` asks of a body and lowered with them, so
// the form that leaves is complete. It joins the lowering above to what
// `collection` finds, which is why it stands above the lowerings. Nothing
// comes back where the lowering reported into `sink`.
auto LowerUnitToExecutable(
    const mir::CompilationUnit& unit, const mir_transform::PassOptions& passes,
    const TypeOperationCollection& collection, diag::DiagnosticSink& sink)
    -> std::optional<lir::CompilationUnit>;

// The form defining each static datum the code of `unit` names, which a target
// compiles beside that code, its pieces of source lying where `positions`
// says. The code only declares each datum, so the code's form reads no
// position, and text that only moves changes this form alone. It reads the
// data the unit counts once its code is lowered, which the bodies built while
// lowering it may add to.
auto LowerStaticData(
    const mir::CompilationUnit& unit, const source::PresumedLocs& positions)
    -> lir::CompilationUnit;

}  // namespace lyra::compiler

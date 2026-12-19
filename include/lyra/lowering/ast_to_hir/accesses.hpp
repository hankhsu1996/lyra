#pragma once

// The cells an evaluation reads and writes that its text fixes (LRM 9.4.2,
// 9.2.2.2.1): the storage elaboration sealed that a waited expression reads,
// and what a body it runs reads and writes outside it and, for a function, the
// static variables it declares. What any of them reaches through a handle is
// the evaluation's to state as it reaches it, and needs nothing stated here.
// Every summary of what a body accesses is built here, from one statement of
// what its code reads, writes, declares and calls, so no kind of code states
// part of it.

#include <span>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/support/event_edge.hpp"

namespace slang::ast {
class ClassType;
class Expression;
class FormalArgumentSymbol;
class ProceduralBlockSymbol;
class SubroutineSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

class StructuralScopeLowerer;

// The storage elaboration sealed that `expr` reads, which a wait for `edge` of
// it watches for as long as it lasts. `lowered` is what lowering `expr` added,
// which names the part `expr` reads where `expr` is that part's select.
template <typename Lowerer>
auto CellsOfWaitedExpression(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::Expression& expr,
    hir::ExprId lowered, support::EventEdge edge)
    -> diag::Result<std::vector<hir::StaticPrefix>>;

// The parts of storage elaboration sealed that a continuous drive of `target`,
// written in `containing`, writes each time it gives a value (LRM 10.3, 28.3):
// what `target` names, as an output argument names the place a call writes
// (LRM 13.5). `lowered` is what lowering `target` added.
auto CellsOfDrivenTarget(
    StructuralScopeLowerer& lowerer, WalkFrame frame,
    const slang::ast::Expression& target, const slang::ast::Symbol& containing,
    hir::ExprId lowered) -> diag::Result<std::vector<hir::StaticPrefix>>;

// The cells a call of `function` reads; what it writes, which an implicit list
// excludes and the run orders by; every static variable it declares, which the
// list excludes; and the calls the list follows out of it. `frame` is the frame
// the body lowered in, after it lowered.
auto AccessesOfFunctionBody(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::SubroutineSymbol& function) -> hir::AccessSummary;

// What a call of the function evaluating `expr` for another construct reads,
// which it states as any function does (LRM 9.4.2, 9.2.2.2.1): the cells its
// text reads and the calls an implicit list follows out of it, and what it
// writes, which that list excludes. `expr` stands as the actual of a formal of
// `result_direction`, so a place it names is read for a `const ref`, written
// for an `output`, and read and written for an `inout` or a `ref`, as the call
// does (LRM 13.5). A wait asks it wherever it evaluates the value, and a list
// wherever the call it follows leaves a formal to its default (LRM 13.5.3).
// `frame` is the evaluating function's. Each of `parameters` is a formal the
// evaluating function is handed, bound to what the call passed for it, which
// the calling text states as it passes it; so naming one states nothing.
auto AccessesOfEvaluator(
    ProcessLowerer& proc, WalkFrame frame, const slang::ast::Expression& expr,
    hir::ParamDirection result_direction,
    std::span<const slang::ast::FormalArgumentSymbol* const> parameters)
    -> hir::AccessSummary;

// The cells constructing an object of `cls` reads (LRM 9.4.2): its property
// initializers, the body of `constructor`, which is null for the implicit
// `new` (LRM 8.7), and `base_clause`, the arguments an extends specifier hands
// the base (LRM 8.17), null where the constructor's own body hands them or
// none are handed; the base's construction states its own. `frame` is the
// constructor body's frame.
auto AccessesOfConstruction(
    ProcessLowerer& proc, WalkFrame frame, const slang::ast::ClassType& cls,
    const slang::ast::SubroutineSymbol* constructor,
    const slang::ast::Expression* base_clause) -> hir::AccessSummary;

// What an `always_comb` / `always_latch` accesses, which its implicit list is
// collected from (LRM 9.2.2.2.1): what its own text reads and writes, and each
// function call it makes, which states what that function reads, writes and
// declares once, ahead of the first run.
auto AccessesOfProcedure(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ProceduralBlockSymbol& procedure)
    -> diag::Result<hir::AccessSummary>;

// What an `initial`, a general `always` or an `always_ff` writes as its body
// runs, for the run to order what those writes wake after it, and to name what
// they wake once a time slot is given up: what its own text writes, and each
// function call it makes, which states what that function writes. It states no
// read. Where what it writes cannot be stated it is marked so.
auto WritesOfProcedure(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ProceduralBlockSymbol& procedure) -> hir::AccessSummary;

}  // namespace lyra::lowering::ast_to_hir

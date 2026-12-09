#pragma once

// The cells an evaluation reads that its text fixes (LRM 9.4.2, 9.2.2.2.1): the
// storage elaboration sealed that a waited expression reads, and what a body
// it runs reads and writes outside it and, for a function, the static
// variables it declares. What any of them reaches through a handle is the
// evaluation's to state as it reaches it, and needs nothing stated here. Every
// read set a body states is built here, from one statement of what its code
// reads, writes, declares and calls, so no kind of code states part of it.

#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"

namespace slang::ast {
class ClassType;
class Expression;
class ProceduralBlockSymbol;
class SubroutineSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// The storage elaboration sealed that `expr` reads, which a wait on it watches
// for as long as it lasts. `lowered` is what lowering `expr` added, which
// names the part `expr` reads where `expr` is that part's select.
template <typename Lowerer>
auto CellsOfWaitedExpression(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::Expression& expr,
    hir::ExprId lowered) -> diag::Result<std::vector<hir::SensitivityEntry>>;

// The cells a call of `function` reads, what an implicit list excludes of
// them -- what it writes and every static variable it declares -- and the
// calls the list follows out of it. `frame` is the frame the body lowered in,
// after it lowered.
auto ReadsOfFunctionBody(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::SubroutineSymbol& function) -> hir::Reads;

// What a call of the function evaluating `expr` for another construct reads,
// which it states as any function does (LRM 9.4.2, 9.2.2.2.1): the cells its
// text reads and the calls an implicit list follows out of it, and what it
// writes, which that list excludes. `expr` stands as the actual of a formal of
// `result_direction`, so a place it names is read for a `const ref`, written
// for an `output`, and read and written for an `inout` or a `ref`, as the call
// does (LRM 13.5). A wait asks it wherever it evaluates the value, and a list
// wherever the call it follows leaves a formal to its default (LRM 13.5.3).
// `frame` is the evaluating function's.
auto ReadsOfEvaluator(
    ProcessLowerer& proc, WalkFrame frame, const slang::ast::Expression& expr,
    hir::ParamDirection result_direction) -> hir::Reads;

// The cells constructing an object of `cls` reads (LRM 9.4.2): its property
// initializers, the body of `constructor`, which is null for the implicit
// `new` (LRM 8.7), and `base_clause`, the arguments an extends specifier hands
// the base (LRM 8.17), null where the constructor's own body hands them or
// none are handed; the base's construction states its own. `frame` is the
// constructor body's frame.
auto ReadsOfConstruction(
    ProcessLowerer& proc, WalkFrame frame, const slang::ast::ClassType& cls,
    const slang::ast::SubroutineSymbol* constructor,
    const slang::ast::Expression* base_clause) -> hir::Reads;

// The implicit list of an `always_comb` / `always_latch` (LRM 9.2.2.2.1): what
// its own text reads and writes, and each function call it makes, which states
// what that function reads, writes and declares once, ahead of the first run.
auto ReadsOfProcedure(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ProceduralBlockSymbol& procedure)
    -> diag::Result<hir::Reads>;

}  // namespace lyra::lowering::ast_to_hir

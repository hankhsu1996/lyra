#pragma once

#include "lyra/base/arena.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"

namespace lyra::hir {

// Whether evaluating `id` does nothing but read storage: it calls nothing,
// writes nothing, reaches nothing through a class handle or a virtual
// interface, reads no member of a tagged union, whose tag may name another (LRM
// 11.9), and makes no conversion whose operand may not fit its type: of a
// stream of bits (LRM 6.24.3, 11.4.14.3), or of an array whose size the run
// decides to one of a fixed size (LRM 7.6). So it can neither change what
// anything reads nor fail, and nothing in it depends on which process runs it.
// That is what makes where it runs unobservable: a wait on such an expression
// may be decided where a write lands rather than by resuming the waiting
// process (LRM 4.7). Any call counts, since what a system function or a
// built-in method does is not stated here. `exprs` are of a body of `unit`.
[[nodiscard]] auto ReadsStorageOnly(
    const CompilationUnit& unit, const base::Arena<Expr, ExprId>& exprs,
    ExprId id) -> bool;

// The same but for failing, which evaluating it may do. Where it runs is then
// unobservable only to a caller that settles the failure where the waiting
// process would have met it.
[[nodiscard]] auto ReadsStorageOrFails(
    const base::Arena<Expr, ExprId>& exprs, ExprId id) -> bool;

// As `ReadsStorageOnly`, and every place it reads exists from elaboration on:
// none is a variable or a pattern binding a body declares. Such an expression
// means the same wherever in the body it is evaluated, ahead of any declaration
// the body makes included.
[[nodiscard]] auto ReadsElaboratedStorageOnly(
    const CompilationUnit& unit, const base::Arena<Expr, ExprId>& exprs,
    ExprId id) -> bool;

}  // namespace lyra::hir

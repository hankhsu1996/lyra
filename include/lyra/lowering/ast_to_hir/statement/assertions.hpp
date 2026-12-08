#pragma once

// Lowering of assertion statements:
//   - Simple immediate assert / assume / cover (LRM 16.3)
//   - Concurrent assert / assume / cover (LRM 16.14)
//   - expect (LRM 16.17)

#include <unordered_set>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/assertion_policy.hpp"

namespace slang::ast {
class ConcurrentAssertionStatement;
class ImmediateAssertionStatement;
class ProceduralBlockSymbol;
class Statement;
class StatementBlockSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// The assertion a procedure is, where its enabling condition is 1, together
// with the block a statement label put around it.
//
// `assertion` is null for every procedure that is not one. A concurrent
// assertion written as a module item is `always` around that assertion (LRM
// 16.14.5), and an `always` whose whole content is one concurrent assertion
// reaches it on every pass and under no condition, which is the same thing: the
// enabling condition is what separates the two placements and here there is
// none. The front end presents both spellings as a procedure, so the reading is
// of what the procedure contains rather than of which syntax produced it.
//
// `named_block` is the block a label named (LRM 9.3.5), and is null where the
// source wrote no label. Reaching the assertion means passing through whatever
// encloses it, and a named block is not scenery: its identity is minted before
// any body lowers, because a name is what something else can reach it by, so
// the walk that passes through one is what fills that identity in.
struct StaticConcurrentAssertion {
  const slang::ast::ConcurrentAssertionStatement* assertion = nullptr;
  const slang::ast::StatementBlockSymbol* named_block = nullptr;
};

[[nodiscard]] auto StaticConcurrentAssertionOf(
    const slang::ast::ProceduralBlockSymbol& proc) -> StaticConcurrentAssertion;

// Whether a concurrent assertion is evaluated at all. Two things answer it and
// neither is a property of where the assertion is written, which is why both
// placements ask this rather than deciding for themselves: simulation checks
// the directive -- LRM 16.14.4 exempts `restrict`, which states a constraint
// for a formal tool to converge a proof on and carries no action block -- and
// the policy in force does not elide the family. One that is not evaluated runs
// nothing, so a run carrying it and a run with it deleted are the same run. An
// expect is no such statement: its process waits there for the answer (LRM
// 16.17), so deleting it changes when everything after it runs, and it is
// always evaluated.
[[nodiscard]] auto EvaluatedInSimulation(
    const slang::ast::ConcurrentAssertionStatement& assertion,
    support::AssertionPolicy policy) -> bool;

// The outermost blocks the statements of `body` that `policy` leaves out open.
// Such a statement takes what it declares out of the design with it, so no
// scope declares what these blocks write and no name reaches into them. A
// block around one -- the one a label opens (LRM 9.3.5) among them -- stays,
// since the body around it still runs it.
[[nodiscard]] auto BlocksLeftOut(
    const slang::ast::Statement& body, support::AssertionPolicy policy)
    -> std::unordered_set<const slang::ast::StatementBlockSymbol*>;

// Declares the statement being lowered, written at `span`, as one the
// assertion control tasks select (LRM 20.11), in the scope it stands in.
[[nodiscard]] auto DeclareControlledAssertion(
    const WalkFrame& frame, support::AssertionType type,
    std::optional<support::AssertionDirectiveType> directive,
    diag::SourceSpan span) -> hir::ControlledAssertionId;

auto LowerImmediateAssertionStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ImmediateAssertionStatement& as, diag::SourceSpan span)
    -> diag::Result<hir::Stmt>;

// The assertion itself, for both the form a procedure runs and the form a scope
// declares. What differs between them is where the statements an outcome
// selects live, which is the caller's own body either way.
auto LowerConcurrentAssertion(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ConcurrentAssertionStatement& as, diag::SourceSpan span)
    -> diag::Result<hir::ConcurrentAssertion>;

// The statement a procedure reaches: a concurrent assertion, or an expect,
// which only a procedure can reach because it is a wait (LRM 16.17).
auto LowerConcurrentAssertionStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ConcurrentAssertionStatement& as, diag::SourceSpan span)
    -> diag::Result<hir::Stmt>;

}  // namespace lyra::lowering::ast_to_hir

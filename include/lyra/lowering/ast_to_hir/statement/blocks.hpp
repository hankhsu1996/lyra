#pragma once

// Lowering of sequential / parallel block statements: BlockStatement
// (LRM 9.3.1 begin-end / 9.3.2 fork-join), StatementList (the embedded list
// form), and the fork-join branch construction shared by both.

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace slang::ast {
class BlockStatement;
class Statement;
class StatementList;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

auto LowerStatementListStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::StatementList& list, source::Span span)
    -> diag::Result<hir::Stmt>;

auto LowerBlockStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::BlockStatement& block, source::Span span)
    -> diag::Result<hir::Stmt>;

// Defines the scope of each block a statement that never runs opens, nested as
// the source nests them, as lowering the statement would have. A block is a
// scope of the design whether or not anything in it runs (LRM 9.3.4): its
// static variables are written in it, and a name elsewhere reaches it (LRM
// 23.9). Nothing that runs is lowered, so a variable that lives only while its
// block runs has nowhere to live and is not declared.
void DefineScopesOf(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::Statement& stmt);

}  // namespace lyra::lowering::ast_to_hir

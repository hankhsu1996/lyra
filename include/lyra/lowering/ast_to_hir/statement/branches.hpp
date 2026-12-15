#pragma once

// Lowering of branching statements:
//   - Conditional / if-else (LRM 12.4)
//   - Case (LRM 12.5)
//   - CaseInside (LRM 12.5.4)
//   - Pattern-matching case (LRM 12.6.1)
//   - Randcase (LRM 18.16)

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace slang::ast {
class CaseStatement;
class ConditionalStatement;
class PatternCaseStatement;
class RandCaseStatement;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

auto LowerConditionalStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ConditionalStatement& cs, source::Span span)
    -> diag::Result<hir::Stmt>;

auto LowerCaseStmt(
    ProcessLowerer& proc, WalkFrame frame, const slang::ast::CaseStatement& cs,
    source::Span span) -> diag::Result<hir::Stmt>;

auto LowerPatternCaseStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::PatternCaseStatement& cs, source::Span span)
    -> diag::Result<hir::Stmt>;

auto LowerRandCaseStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::RandCaseStatement& rs, source::Span span)
    -> diag::Result<hir::Stmt>;

}  // namespace lyra::lowering::ast_to_hir

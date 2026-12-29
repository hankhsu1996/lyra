#pragma once

#include <optional>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/Symbol.h>

#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace lyra::lowering::ast_to_hir {

class StructuralScopeLowerer;
class UnitLowerer;

// For each operand of `expr`, in the order written, the declaration of the net
// it names part of: a net or a constant select of one, with selects folded
// against `eval_scope`, and nothing for an operand that names no net. A
// concatenation or an assignment pattern nested in another contributes its own
// operands, and a name a modport joins several nets under contributes each net
// it joins, so where every one names a net `expr` is a net lvalue (LRM 10.11
// `net_lvalue`). A select of such a name contributes them too where they are of
// one net type, and nothing where they are not, since which of them it reaches
// is not known here. A net named twice is listed twice. A net whose kind no
// declaration here can hold is refused where it is declared.
auto NetsOfOperands(
    UnitLowerer& unit_lowerer, const slang::ast::Symbol& eval_scope,
    const slang::ast::Expression& expr)
    -> diag::Result<std::vector<std::optional<hir::StructuralNetDecl>>>;

// The net lvalue `expr`, as one side of a join (LRM 10.11 `net_lvalue`), or a
// refusal where some operand names no part of a net. `eval_scope` is the symbol
// the selects are folded against, and `code` is the construct's own diagnostic
// code, since what reaches this is a port connection or an alias and a refusal
// belongs to whichever one it is.
auto NetSideOfLvalue(
    StructuralScopeLowerer& scope, const slang::ast::Symbol& eval_scope,
    const slang::ast::Expression& expr, source::Span span, diag::DiagCode code,
    WalkFrame frame) -> diag::Result<hir::ExprId>;

}  // namespace lyra::lowering::ast_to_hir

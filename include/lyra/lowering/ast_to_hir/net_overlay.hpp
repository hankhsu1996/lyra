#pragma once

#include <optional>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/Symbol.h>

#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace lyra::lowering::ast_to_hir {

class StructuralScopeLowerer;
class UnitLowerer;

// For each operand of `expr`, in the order written, the declaration of the net
// it names part of: a net or a constant select of one, with selects folded
// against `eval_scope`, and nothing for an operand that names no net or names
// no one net -- a select of a name a modport joins several under. A
// concatenation nested in another contributes its own operands, and such a
// name whole contributes each net it joins, so where every one names a net
// `expr` is a net lvalue (LRM 10.11 `net_lvalue`). A net named twice is listed
// twice. A net whose kind no declaration here can hold is refused where it is
// declared.
auto NetsOfOperands(
    UnitLowerer& unit_lowerer, const slang::ast::Symbol& eval_scope,
    const slang::ast::Expression& expr)
    -> diag::Result<std::vector<std::optional<hir::StructuralNetDecl>>>;

// The parts of nets a net lvalue names, as one side of a join (LRM 10.11
// `net_lvalue`). A name with a constant select names one part; a concatenation
// names its operands' parts, in the order written. `eval_scope` is the symbol
// the selects are folded against, and `code` is the construct's own diagnostic
// code, since what reaches this is a port connection or an alias and a refusal
// belongs to whichever one it is.
auto NetSideOfLvalue(
    StructuralScopeLowerer& scope, const slang::ast::Symbol& eval_scope,
    const slang::ast::Expression& expr, source::Span span, diag::DiagCode code,
    WalkFrame frame) -> diag::Result<hir::NetSide>;

}  // namespace lyra::lowering::ast_to_hir

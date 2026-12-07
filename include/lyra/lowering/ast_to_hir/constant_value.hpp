#pragma once

#include <slang/ast/types/Type.h>
#include <slang/numeric/ConstantValue.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/hir/constant_value.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/type_id.hpp"

namespace lyra::lowering::ast_to_hir {

// A value the front end settled, `cv` of the type `type`, in its HIR form: a
// scalar leaf, or an unpacked aggregate's values in position order, each at
// the type its position has. It is what a parameter (LRM 6.20) and an unpacked
// structure member's default (LRM 7.2.2) carry. Self-contained: no expr arena,
// because a value references nothing. Packed aggregates never reach here --
// slang folds them to a single integral value. A value holding an array with
// no size of its own is not yet supported, wherever it is read.
auto MakeConstantValue(
    const slang::ConstantValue& cv, const slang::ast::Type& type,
    diag::SourceSpan span) -> diag::Result<hir::ConstantValue>;

// The same as an HIR constant of `type`, a `ConstantExpr` carrying its value.
// Used wherever a slang-folded constant is spliced into the HIR -- type queries
// and values a parent hands a child.
auto MakeConstantValueExpr(
    const slang::ConstantValue& cv, const slang::ast::Type& value_type,
    hir::TypeId type, diag::SourceSpan span) -> diag::Result<hir::Expr>;

// The same for a value already in its HIR form, as a parameter's is read.
auto MakeConstantValueExpr(
    hir::ConstantValue value, hir::TypeId type, diag::SourceSpan span)
    -> hir::Expr;

}  // namespace lyra::lowering::ast_to_hir

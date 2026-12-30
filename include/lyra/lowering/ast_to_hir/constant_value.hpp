#pragma once

#include <expected>

#include <slang/ast/types/Type.h>
#include <slang/numeric/ConstantValue.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/constant_value.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/stated_run_time_class.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"

namespace slang::ast {
class Symbol;
class ValueSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// `symbol` where it declares a constant holding a value, which a value
// parameter (LRM 6.20.2) and a specparam (LRM 6.20.5) alike do; null for any
// other declaration.
auto DeclaredConstant(const slang::ast::Symbol& symbol)
    -> const slang::ast::ValueSymbol*;

// The value the front end settled `constant`, a declared constant, to.
auto SettledValueOf(const slang::ast::ValueSymbol& constant)
    -> const slang::ConstantValue&;

// A value the front end settled, `cv` of the type `type`, in its HIR form: a
// scalar leaf, or an unpacked aggregate's values in position order, each at
// the type its position has. It is what a parameter (LRM 6.20) and an unpacked
// structure member's default (LRM 7.2.2) carry. Self-contained: no expr arena,
// because a value references nothing. Packed aggregates never reach here --
// slang folds them to a single integral value. A value holding an array with
// no size of its own is not yet supported, wherever it is read, and is refused
// at `span`.
auto MakeConstantValue(
    const slang::ConstantValue& cv, const slang::ast::Type& type,
    source::SpanId span) -> diag::Result<hir::ConstantValue>;

// Whether a value of `type` is one a specialization states as data for the code
// it shares to read: an integral value, a real or a string.
auto IsStatedAsData(const slang::ast::Type& type) -> bool;

// The value the front end settled `constant` to, of a type so stated.
auto StatedValueOf(const slang::ast::ValueSymbol& constant) -> hir::StatedValue;

// The refusal of a constant of `type`, read at `span`, whose value has no HIR
// form.
auto ConstantNotYetSupported(const slang::ast::Type& type, source::SpanId span)
    -> std::unexpected<diag::Diagnostic>;

// The same as an HIR constant of `type`, a `ConstantExpr` carrying its value.
// Used wherever a slang-folded constant is spliced into the HIR -- type queries
// and values a parent hands a child.
auto MakeConstantValueExpr(
    const WalkFrame& frame, const slang::ConstantValue& cv,
    const slang::ast::Type& value_type, hir::TypeId type, source::Span written)
    -> diag::Result<hir::Expr>;

// The same for a value already in its HIR form, as a parameter's is read.
auto MakeConstantValueExpr(
    hir::ConstantValue value, hir::TypeId type, source::SpanId span)
    -> hir::Expr;

}  // namespace lyra::lowering::ast_to_hir

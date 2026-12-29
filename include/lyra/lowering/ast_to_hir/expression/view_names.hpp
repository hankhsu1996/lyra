#pragma once

// Lowering of a name a modport defines by an expression rather than by naming
// one of its interface's items (LRM 25.5.4) -- `.low(data[3:0])` or
// `.plus(data + 1)`. A name standing for storage is a use of that storage, and
// one the view computes is a call of the function the interface evaluates it
// in, which is handed the members the expression reads. So the sampled value
// of such a name is that of any call, the function called on the sampled
// values of its arguments (LRM 16.5.1).

#include <span>
#include <string_view>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"

namespace slang::ast {
class HierarchicalValueExpression;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// Where the interface class `scope_class` records published, in its view
// `modport`, the name `name`.
auto PublishedViewNameOf(
    const UnitLowerer& unit_lowerer, hir::ScopeClassId scope_class,
    std::string_view modport, std::string_view name)
    -> hir::PublishedViewNameId;

// The value of `name`, which a view computes: a call of the function the
// interface evaluates it in, on the instance `receiver` reaches. `members`
// reads each member the name's expression reads, in the order the interface
// published them.
auto MakeViewValueCall(
    const UnitLowerer& unit_lowerer, hir::UnitObjectReceiver receiver,
    hir::ScopeClassId scope_class, hir::PublishedViewNameId name,
    std::span<const hir::ExprId> members, source::SpanId span) -> hir::Expr;

// A name a view defines, reached by a hierarchical path: through the interface
// port that selected the view, or down to an instance the design declares.
auto LowerRoutedViewName(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::HierarchicalValueExpression& hve, source::Span written)
    -> diag::Result<hir::Expr>;

}  // namespace lyra::lowering::ast_to_hir

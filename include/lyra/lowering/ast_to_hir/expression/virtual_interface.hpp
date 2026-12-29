#pragma once

// Lowering of what is reached through a virtual interface (LRM 25.9): the
// variables of the instance it holds, the names its modport defines, the
// interfaces that instance instantiates, the subroutines they declare, and the
// constants of all of them. The virtual interface's type names the interface
// and its parameters, so every position is counted out of what that interface
// published where this unit compiles, every constant is the value the type
// fixes, and only the instance is chosen when the access runs.

#include <string_view>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace slang::ast {
class Scope;
class Symbol;
class Type;
class VirtualInterfaceType;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// The scope declaring `scope`'s names, reached from the instance the virtual
// interface `handle` holds: that instance where `scope` is its body, or an
// interface it instantiates or a generate block inside it, a step onto each on
// the way down. `place` is where that leaves the descent: the scope of
// another unit it stands on and the named blocks and subroutines of it
// `scope` sits in, under which a name declared in `scope` is counted out of
// what that scope published.
struct HeldDescent {
  hir::InterfaceInstanceAccessExpr instance;
  InPublishedScope place;
};

// `name` is what the source names in `scope`, or `scope` itself, for a refusal
// to say.
auto DescendThroughHandle(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, hir::ExprId handle,
    const slang::ast::VirtualInterfaceType& handle_type,
    const slang::ast::Scope& scope, std::string_view name, source::Span span)
    -> diag::Result<HeldDescent>;

// A member of the interface instance `handle` holds, `handle` being the already
// lowered virtual interface and `member` what the front end resolved the name
// to in the interface the handle's type names, or in the modport it selects. A
// constant is the value the handle's type fixes, read as `member_type`; any
// other position is counted out of what that interface published, so a name it
// did not publish has nothing to compile against.
auto LowerVirtualInterfaceMember(
    UnitLowerer& unit_lowerer, WalkFrame frame, hir::ExprId handle,
    const slang::ast::VirtualInterfaceType& handle_type,
    const slang::ast::Symbol& member, const slang::ast::Type& member_type,
    source::Span span) -> diag::Result<hir::Expr>;

}  // namespace lyra::lowering::ast_to_hir

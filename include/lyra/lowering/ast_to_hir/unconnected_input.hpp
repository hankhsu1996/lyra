#pragma once

#include <functional>

#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/types/Type.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::lowering::ast_to_hir {

// The first part of a value of `type` that the pull `pull` places no logic
// value on (LRM 22.9, 28.10), or null where it places one on every position or
// there is no pull. A pull places its value on bits, so what it misses is a
// part that is no bit.
[[nodiscard]] auto PartThePullMisses(
    support::UnconnectedDrive pull, const slang::ast::Type& type)
    -> const slang::ast::Type*;

// The refusal of the input `port` left unconnected where its definition pulls
// such inputs (LRM 22.9): the pull places a value on each bit (LRM 28.10), and
// the standard gives `missed`, the part of the port's type that is no bit,
// nothing in its place. What the user can do about it depends on whether an
// instance or the choice of tops leaves the input unconnected, so the caller
// adds that as a note.
[[nodiscard]] auto PullOfAValueWithoutBits(
    diag::SourceSpan span, const slang::ast::PortSymbol& port,
    const slang::ast::Type& missed) -> diag::Diagnostic;

// Where an input port's connection lands, for the member `port` reaches: a
// member owning no cell is bound to whatever the connection gives it (LRM
// 23.3.3.2), and one owning a cell is written at the part of it the port
// stands for, which `part` builds in the scope the connection is recorded in.
[[nodiscard]] auto InputPortEndpoint(
    const hir::ValueRoute& port, const std::function<hir::ExprId()>& part)
    -> hir::PortEndpoint;

// The connection of an input part an instance leaves unconnected, carrying the
// pull `pull` the child's definition gives it (LRM 22.9).
[[nodiscard]] auto UnconnectedInputConnection(
    support::UnconnectedDrive pull, const hir::ValueRoute& port,
    const std::function<hir::ExprId()>& part) -> hir::DataPortConnection;

// The value an omitted input port takes (LRM 23.2.2.4): its default, which is
// evaluated in the child's scope and not the instantiator's, so the child is
// asked for it -- a call of `evaluate` on the object `child`, of the class
// `scope_class` that `published` states, as a defaulted argument is supplied
// at a call site. The port takes that value as it takes any value connected to
// it.
[[nodiscard]] auto PortDefault(
    const hir::ScopeClassSignature& published, hir::ScopeClassId scope_class,
    hir::PublishedCallableId evaluate, hir::RoutedObjectRef child,
    diag::SourceSpan span) -> hir::Expr;

}  // namespace lyra::lowering::ast_to_hir

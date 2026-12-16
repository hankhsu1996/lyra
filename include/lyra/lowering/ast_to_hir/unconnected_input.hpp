#pragma once

#include <functional>
#include <span>
#include <vector>

#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/types/Type.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/source/span_id.hpp"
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
    source::SpanId span, const slang::ast::PortSymbol& port,
    const slang::ast::Type& missed) -> diag::Diagnostic;

// Where an input port's connection lands, and the parts of the child's member
// it writes there each time it runs.
struct InputLanding {
  hir::PortEndpoint endpoint;
  std::vector<hir::StaticPrefix> writes;
};

// The input part of a port an instance connects: the member `route` reaches,
// as `cell` names it in the unit `unit` records the connection in, and the
// descent `path` into it the part is (LRM 23.2.2.2), which `part` builds as an
// expression of that scope. Each is made only where the landing needs it, since
// a name the unit records is a member its class carries.
struct InputPart {
  const hir::CompilationUnit* unit;
  const hir::ValueRoute* route;
  std::function<hir::RoutedValueRef()> cell;
  std::span<const hir::PublishedSelector> path;
  std::function<hir::ExprId()> part;
};

// Where an input port's connection lands: a member owning no cell is bound to
// whatever the connection gives it (LRM 23.3.3.2), and none of it is written;
// one owning a cell is written at the part of it the port stands for.
[[nodiscard]] auto InputPortLanding(const InputPart& input) -> InputLanding;

// The connection of an input part an instance leaves unconnected, carrying the
// pull `pull` the child's definition gives it (LRM 22.9).
[[nodiscard]] auto UnconnectedInputConnection(
    support::UnconnectedDrive pull, const InputPart& input)
    -> hir::DataPortConnection;

// The value an omitted input port takes (LRM 23.2.2.4): its default, which is
// evaluated in the child's scope and not the instantiator's, so the child is
// asked for it -- a call of `evaluate` on the object `child`, of the class
// `scope_class` that `published` states, as a defaulted argument is supplied
// at a call site. The port takes that value as it takes any value connected to
// it.
[[nodiscard]] auto PortDefault(
    const hir::ScopeClassSignature& published, hir::ScopeClassId scope_class,
    hir::PublishedCallableId evaluate, hir::RoutedObjectRef child,
    source::SpanId span) -> hir::Expr;

}  // namespace lyra::lowering::ast_to_hir

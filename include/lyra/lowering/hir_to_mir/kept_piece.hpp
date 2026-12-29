#pragma once

#include <optional>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/sampled_places.hpp"

namespace lyra::lowering::hir_to_mir {

// What a history keeps of a piece at each tick: the piece's sampled value; for
// the triggered state of an event, the state in the Postponed region of the
// tick's time step, false before any tick (LRM 16.5.1); or, for a member
// reached through a virtual interface (LRM 25.9), which lies in whichever
// instance the handle names, that member of every scope of the class the access
// lands in, whole, of which a read takes the one the handle names then.
struct KeptAsValue {
  auto operator==(const KeptAsValue&) const -> bool = default;
};
struct KeptAsTriggeredState {
  auto operator==(const KeptAsTriggeredState&) const -> bool = default;
};
using KeptAs =
    std::variant<KeptAsValue, KeptAsTriggeredState, MemberOfEveryScope>;

// One piece of a sampled value function's operand whose past values a history
// keeps, per tick of its clock (LRM 16.9.3). A read of the operand as of an
// earlier tick evaluates the operand where the call stands, and answers each
// such piece with what the history kept.
//
// `through` is what the piece is read through when it stands inside further
// sampled value functions of the operand, outermost first, each named by its
// call: what is kept at each tick is then the piece as of the inner function's
// own earlier tick, which that function's history holds.
struct KeptPiece {
  hir::ExprId piece;
  std::vector<hir::ExprId> through;
  KeptAs kept_as;

  auto operator==(const KeptPiece&) const -> bool = default;
};

// Whether `kind` is a constant cast, whose sampled value is its argument's
// current value (LRM 16.5.1) and whose value a procedural concurrent assertion
// saves (LRM 16.14.6.1).
[[nodiscard]] auto IsConstCast(hir::ConversionKind kind) -> bool;

// The variable `expr` reads, where it is a read of a variable a body declares.
[[nodiscard]] auto ProceduralVarRead(const hir::Expr& expr)
    -> std::optional<hir::ProceduralVarId>;

// What the history of the sampled value function `call` keeps. A piece is a
// largest part of the operand that reads a variable the standard samples, and
// nothing read as it is now -- an automatic variable, a constant cast, a value
// an iteration or a pattern binds -- and makes no call. Operators and selects
// compute the same over the values of an earlier tick whenever they run, so
// their result is what is kept. A call is made where the operand is read, over
// its arguments' past values; keeping what it answered at the tick, which LRM
// 16.9.3 asks for, is not yet implemented, so a function reading what no
// argument names answers from the run as it is now. The triggered state of an
// event is a piece of its own, the event it is asked of included, since it is
// as of another region than what stands around it. A read of a member through
// a virtual interface is a piece of its own whatever selects it, since which
// instance it reads is known only where the operand is read; what selects it is
// evaluated there, over what that member held at the earlier tick, and the
// handle naming the instance is read as of that tick.
[[nodiscard]] auto KeptPieces(const hir::ProceduralBody& body, hir::ExprId call)
    -> std::vector<KeptPiece>;
// The same, for a function written among a scope's own expressions.
[[nodiscard]] auto KeptPieces(
    const hir::StructuralScope& scope, hir::ExprId call)
    -> std::vector<KeptPiece>;

// The event whose ticks `call` counts, where it is a sampled value function
// that reaches across them (LRM 16.9.3), and nothing for any other expression.
[[nodiscard]] auto SampledClockOf(const hir::Expr& call)
    -> const hir::ClockingEvent*;

// The operand of the sampled value function `call`.
[[nodiscard]] auto SampledOperandOf(const hir::Expr& call) -> hir::ExprId;

// Every sampled value function among `exprs` that keeps a history, in the
// order the arena holds them, which puts each after those in its own operand.
[[nodiscard]] auto SampledValueCalls(
    const base::Arena<hir::Expr, hir::ExprId>& exprs)
    -> std::vector<hir::ExprId>;

}  // namespace lyra::lowering::hir_to_mir

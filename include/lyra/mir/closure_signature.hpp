#pragma once

#include <optional>
#include <vector>

#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/callable_bounds.hpp"

namespace lyra::mir {

// The receiver a closure's body is entered on, which is what its kind is, as
// rustc's `closure_env_ty` states one from the other: a read-only borrow of
// the closure for `Fn`, a mutable borrow for `FnMut`, and the box it was made
// in for `FnOnce`, which the body takes over.
[[nodiscard]] auto ClosureReceiverType(
    const TypePool& types, ClosureId closure, support::ClosureKind kind)
    -> TypeId;

// The kind of the closure whose body is `invoke`, read off the receiver that
// body is entered on.
[[nodiscard]] auto ClosureKindOf(
    const TypePool& types, const CallableCode& invoke) -> support::ClosureKind;

// The erased callable the closure whose body is `invoke` is made into where its
// type stops being known: one of its kind, taking what its body takes and
// answering what its body answers.
[[nodiscard]] auto ErasedTypeOf(
    const TypePool& types, const CallableCode& invoke) -> TypeId;

// A closure made one of no known type, which is how a closure is handed to
// the library without its type, as rustc's unsizing coercion makes
// a `Box<dyn FnMut>` of a `Box<T>` or a `&dyn FnMut` of a `&T`: the closure,
// and the erased callable it is made.
struct ClosureErasure {
  ClosureId closure;
  TypeId erased;
};

// The erasure making a value of `from` one of `to`: `from` holds a closure as
// `to` holds an erased callable -- both a box, or both a borrow of one
// mutability. Nothing for any other pair.
[[nodiscard]] auto ClosureErasureOf(
    const TypePool& types, TypeId from, TypeId to)
    -> std::optional<ClosureErasure>;

// The closure a value of `type` hands over where it is a pointer owning nothing
// to a closure of known type, as a placement answers for one made in storage
// another owns, and nothing otherwise. Such a pointer is itself callable, as
// Rust's `&F` is wherever `F` is, so whatever takes one takes a closure.
[[nodiscard]] auto BorrowedClosureOf(const TypePool& types, TypeId type)
    -> const ClosureType*;

// The closure of no known type a value of `type` hands over where it is a
// pointer or a reference to one, and nothing otherwise.
[[nodiscard]] auto ErasedCallableOf(const TypePool& types, TypeId type)
    -> const ErasedCallableType*;

// An operand of a call that hands closures or started bodies over, and the
// bounds the entry called states for it, as a Rust callee states bounds on
// each callable parameter.
struct CallableArgument {
  ExprId operand;
  support::CallableBounds bounds;
};

// The operands of `call`, a node of `block`, that hand closures or started
// bodies over -- a box or a borrow of a closure of no known type, a closure
// made in place, a started body, or a run of them -- in order, each with the
// bounds its entry states for it; none for a call of anything but an entry of
// the runtime library.
[[nodiscard]] auto CallableArgumentsOf(
    const TypePool& types, const Block& block, const CallExpr& call)
    -> std::vector<CallableArgument>;

}  // namespace lyra::mir

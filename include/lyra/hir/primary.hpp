#pragma once

#include <string>
#include <variant>

#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/real_bits.hpp"
#include "lyra/hir/value_ref.hpp"

namespace lyra::hir {

struct IntegerLiteral {
  IntegralConstant value;

  auto operator==(const IntegerLiteral&) const -> bool = default;
};

struct StringLiteral {
  std::string value;

  auto operator==(const StringLiteral&) const -> bool = default;
};

struct RealLiteral {
  RealBits value;

  auto operator==(const RealLiteral&) const -> bool = default;
};

// LRM 8.4 `null`: the literal of a handle that refers to nothing. Which type of
// handle it is, where it meets one, the conversion around it says.
struct NullLiteral {
  auto operator==(const NullLiteral&) const -> bool = default;
};

// LRM 8.11 `this`: the handle referring to the object the subroutine it appears
// in was invoked on -- a constructor as much as a method. The other
// class-handle primary, and the counterpart of `null`: one names no object,
// this one names the object running. It stands where the source asks for the
// object itself, and as the object of a method call that names none or names
// `this` (LRM 8.6); a property qualified with `this` names what the bare name
// names and never reaches here.
struct ThisHandle {
  auto operator==(const ThisHandle&) const -> bool = default;
};

// The object a call of `randomize()` randomizes (LRM 18.7, 18.11): every
// instance member the call's constraints or listed arguments find in that
// object's class is reached through it. It is the handle the call was made on,
// evaluated once where the call is.
struct RandomizedObject {
  auto operator==(const RandomizedObject&) const -> bool = default;
};

// LRM 7.10.1 `$` in a queue's index or slice bound: the index of the last
// element of the queue the innermost select enclosing it is taken from. It
// names no queue itself; which one it asks follows from where it stands.
struct QueueLastIndex {
  auto operator==(const QueueLastIndex&) const -> bool = default;
};

// The value the evaluation of `source` gives, named again by the construct that
// evaluates it, as clang's `OpaqueValueExpr` names one. A call computing a name
// through a virtual interface (LRM 25.5.4, 25.9) evaluates the handle once and
// names it so in each argument it reads out of the instance.
struct OpaqueValueRef {
  ExprId source;

  auto operator==(const OpaqueValueRef&) const -> bool = default;
};

// The routed reference to an object is a primary where an interface instance is
// named as a value (LRM 25.9): the name stands for the instance itself, which a
// virtual interface may then hold, rather than for a member of it.
//
// Primary mirrors LRM 11.2.1 - the atomic leaf level of the expression
// grammar. Refs are listed directly here so the same reference value appears
// identically when the expression is read and when it is written. Read vs write
// is determined by where in the tree the ref appears (a PrimaryExpr held under
// `AssignExpr.lhs` is a write target; the same shape under `BinaryExpr.lhs` is
// a read), not by an extra type tag.
using Primary = std::variant<
    IntegerLiteral, StringLiteral, RealLiteral, NullLiteral, ThisHandle,
    RandomizedObject, QueueLastIndex, ProceduralVarRef, ClassPropertyRef,
    StaticPropertyRef, RoutedValueRef, RoutedViewPlaceRef, RoutedObjectRef,
    ScopeArgumentRef, IterationBindingRef, PatternVarRef, NamespaceValueRef,
    OpaqueValueRef>;

}  // namespace lyra::hir

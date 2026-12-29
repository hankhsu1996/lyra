#pragma once

#include <optional>
#include <vector>

#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::mir {

// The body answering `answers` for a value of `type`, where its interface
// declares the operation as the type's own: the method of the structure or
// the union it is, or the operation of the fixed-size array, the tuple or the
// run-time-sized container it is. A type that has no such operation answers
// through the library.
[[nodiscard]] auto OwnOperationTarget(
    const CompilationUnit& unit, TypeId type, support::ValueOperation answers)
    -> std::optional<DirectTarget>;

// A call of the body `target` names, which answers `answers` of `type`, handing
// it each value as the operation's declaration takes it: borrowed where it
// takes a reference, as the value where it takes the value.
[[nodiscard]] auto OwnOperationCall(
    const CompilationUnit& unit, Builder block, TypeId type,
    DirectTarget target, support::ValueOperation answers,
    std::optional<ExprId> receiver, std::vector<ExprId> operands, TypeId result)
    -> ExprId;

// An item of a trait asked of a value, with `operands` after the value it is
// asked of: the body the type deciding it implements it with, where that type
// is one the compiler builds operations of -- `receiver`'s, or for a question
// asked of a type rather than of a value, the result's -- and the library's
// entry naming the item for every other type. The operands are the same either
// way, since such a type answers the question with the parameters any value
// does. Each is handed as it stands, a place or a value: the body borrows a
// place where it lies, as clang settles an operand's conversion once overload
// resolution chose the callee, and the library's entry takes each operand's
// value.
[[nodiscard]] auto BuildValueOperation(
    const CompilationUnit& unit, Builder block,
    support::LibraryAnsweredItem item, std::optional<ExprId> receiver,
    std::vector<ExprId> operands, TypeId result) -> ExprId;

// The library's entry `entry` called on `receiver` with `operands`, each taken
// as its value, where no type's own body answers it.
[[nodiscard]] auto BuildLibraryCall(
    const CompilationUnit& unit, Builder block, support::BuiltinFn entry,
    std::optional<ExprId> receiver, std::vector<ExprId> operands, TypeId result)
    -> ExprId;

// Reads a simulation value out as the widest machine integer -- the scalar a
// runtime signature takes where it wants a count, an index, or a bit pattern
// rather than an SV-typed value. The result type is that machine integer and
// nothing about the operand changes it, which is why it is stated here once
// instead of at each site that needs a value as a number. A constant reads out
// as a constant, so the answer is then a literal of that machine integer.
[[nodiscard]] auto BuildToInt64Call(
    const CompilationUnit& unit, Builder block, ExprId value) -> ExprId;

// Whether two values of one type are the same bits, unknown bits included, as
// a machine boolean: the type's own comparison, whether it asks if a value
// changed or if two keys are one value.
[[nodiscard]] auto BuildBitIdentity(
    const CompilationUnit& unit, Builder block, ExprId lhs, ExprId rhs)
    -> ExprId;

// Whether `position` is one of the positions from `low` up to `end`, `end`
// itself not among them, each a machine integer, as a machine boolean: none
// where it has an unknown bit, which names no position (LRM 7.4.5, 11.5.1).
[[nodiscard]] auto BuildPositionWithin(
    const CompilationUnit& unit, Builder block, ExprId position, ExprId low,
    ExprId end) -> ExprId;

// How many elements the array of `type` lying at `array` holds, an array whose
// elements a position names, as a machine count: its type's count for a
// fixed-size array, and what its core holds for a run-time-sized one.
[[nodiscard]] auto ElementCount(
    const CompilationUnit& unit, Builder block, TypeId type, ExprId array)
    -> ExprId;

}  // namespace lyra::mir

#pragma once

#include <functional>
#include <optional>
#include <span>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::lowering::hir_to_mir {

// The body answering `source` at an array (LRM 7.4, 7.5, 7.10), built from
// the declaration MIR states for it: an item of a library trait the array's
// type implements, one program over the elements whatever kind of array, or
// one of the kind's own methods or an item of a language trait it implements,
// each built as that kind's table says.
//
// A dynamic array's core decides where its elements lie and when each ends; a
// queue's own bodies decide both, over storage its recycler hands out. A body
// decides every step of the operation and who holds each element at each one.
[[nodiscard]] auto BuildArrayOperationBody(
    const mir::CompilationUnit& unit, const mir::TypeOperationTarget& source)
    -> mir::CallableCode;

// The call of `method` on `receiver` as the container's own operation, where
// MIR declares the method an operation of the receiver's type, an array of
// any kind: the body is handed the receiver and each operand by reference, the
// receiver one it may write through where the method changes it, among them
// where an element of a run-time-sized array lies, to read it or to write it.
// A method taken at a
// type -- an LRM 7.12 method's form with a `with` clause, at the clause's
// closure -- names it in `type_arguments`. Nothing for a receiver whose type
// declares no such operation.
[[nodiscard]] auto ContainerOperationCall(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::ValueOperation method, mir::ExprId receiver,
    const std::vector<mir::ExprId>& operands, mir::TypeId result_type,
    const std::vector<mir::TypeId>& type_arguments = {})
    -> std::optional<mir::Expr>;

// A run-time-sized container of `type` holding `count` replications of
// `items`, each already of the container's element type, in order (LRM
// 10.9.1), made by steps of the block `frame` is lowering: a dynamic array's
// own `new[]` of that many elements, then each written in turn; and a queue of
// none with room for that many, each built in storage its core hands out. No
// declaration bounds it, so what takes it says how much of it is kept (LRM
// 7.10.5). The items are evaluated once, before the count, as they are
// written, and `count`, a machine count, is read once.
[[nodiscard]] auto BuildContainerFromList(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::TypeId type,
    std::vector<mir::ExprId> items, mir::ExprId count) -> mir::ExprId;

// LRM 7.5.1 `new[count]` and `new[count](source)`: a dynamic array of `type`
// holding `count` elements, a machine count, each the element default, or the
// one at the same position of `source`, an array of `type`, where it has one.
[[nodiscard]] auto BuildDynamicArrayNew(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type,
    mir::ExprId count, std::optional<mir::ExprId> source = std::nullopt)
    -> mir::Expr;

// One part of a random variable walked for a call of `randomize()` (LRM
// 18.4), of `type`, for the problem `problem()` reads, as the reference
// `part()` makes names it: walked by its own type's code where the type
// implements the walk, and otherwise named to the problem with its type's
// record; but a structure none of whose members is random holds nothing a call
// chooses, so it is not walked and neither is asked.
void AppendRandomWalkStep(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type,
    const std::function<mir::ExprId()>& part,
    const std::function<mir::ExprId()>& problem);

// A call of one of the walk's own entries, handed the problem and then
// `operands`.
struct RandomWalkCall {
  support::BuiltinFn entry;
  std::vector<mir::ExprId> operands;
};

// Each of `calls`, in order, as a statement, for the problem `problem()`
// reads.
void AppendRandomWalkCalls(
    const mir::CompilationUnit& unit, mir::Builder block,
    std::span<const RandomWalkCall> calls,
    const std::function<mir::ExprId()>& problem);

// The enumeration a value of `type` is made of, arrays of any kind peeled,
// whose members are all a chosen one takes (LRM 18.5); nothing for any other
// type.
[[nodiscard]] auto EnumerationMadeOf(
    const mir::CompilationUnit& unit, mir::TypeId type)
    -> std::optional<mir::TypeId>;

// The walk's step into the member `member` of a structure of `structure`:
// entered by its place and whether its type declares it `randc` (LRM 18.4),
// then told the enumeration it is made of, arrays peeled, where it is made of
// one (LRM 18.5).
[[nodiscard]] auto RandomWalkEnterMember(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId structure,
    base::ComponentIndex member) -> std::vector<RandomWalkCall>;

// How many elements the array of `type` lying at `array` holds, an array whose
// elements a position names, as a machine count: its type's count for a
// fixed-size array, and what its core holds for a run-time-sized one.
[[nodiscard]] auto ElementCount(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type,
    mir::ExprId array) -> mir::ExprId;

// The element at the machine index `index` of the array `array` lies in, an
// array of elements of `element`, reached at `mutability`, as Rust's
// `<[T]>::get_unchecked` and `get_unchecked_mut` reach one: the index counts
// below that array's own count, so nothing about it is checked. A
// run-time-sized array's element lies where its type's own body says, and a
// fixed-size array's where its type's layout places it.
[[nodiscard]] auto UncheckedElement(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId array,
    mir::ExprId index, mir::TypeId element, support::Mutability mutability)
    -> mir::ExprId;

// The record of `type` the library is handed where it is told what a value
// is.
[[nodiscard]] auto TypeRecordOf(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type)
    -> mir::ExprId;

}  // namespace lyra::lowering::hir_to_mir

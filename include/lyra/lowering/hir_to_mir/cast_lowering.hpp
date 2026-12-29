#pragma once

#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// Materializes "view `operand_id` as type `dst_type`" as a value-layer
// `CallExpr` to the matching runtime entry: an integral-to-integral or a
// cross-precision real reshape is a conversion into the destination type; the
// real-integral bridge reads the source out as a machine integer and lands it
// in the destination type; an integral value's bytes and an unpacked array of
// bytes lift to a string, and text lowers into an unpacked array of bytes, each
// through the bits it makes (LRM 5.9); an array is taken into an array of
// another kind element by element (LRM 7.6); an operand whose representation
// already is the destination's is returned unchanged. The (source, destination)
// type pair fully drives the choice; this helper is the one place that makes
// it, and a pair the language defines no conversion for is an internal error.
// Reinterpreting a reference, and converting a machine integer's width, are
// structurally different operations -- each has its own primitive and is
// materialized directly at its producer, not through this helper.
//
// `outer` is the destination scope for any intermediate `ExprId` the helper
// interns when a conversion nests another call.
[[nodiscard]] auto BuildValueConversion(
    const mir::CompilationUnit& unit, mir::Builder outer,
    mir::ExprId operand_id, mir::TypeId dst_type) -> mir::Expr;

// The conversion LRM 11.8.2 puts on a context-determined operand, which differs
// from every other context in what fixes the fill above the operand's width:
// the operand is converted to the propagated type first, so that type's
// signedness decides whether the widening replicates the sign bit, where an
// assignment's right-hand side is extended by its own signedness (LRM 11.8.3).
[[nodiscard]] auto BuildPropagatedConversion(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId operand_id, mir::TypeId dst_type) -> mir::Expr;

// Returns `operand_id` already at `dst_type`: the operand unchanged when its
// type already matches, otherwise the converted expression interned into
// `block`. This is the single entry every semantic store routes its right-hand
// side through to reach the destination's full declared representation, for
// every value family -- the store boundary never decides per type whether a
// conversion applies. Every other assignment-like context (LRM 10.8) routes
// its value through it too.
[[nodiscard]] auto ConvertToType(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId operand_id, mir::TypeId dst_type) -> mir::ExprId;

// `operand_id` at `type` for an operation that settles how it takes it: the
// operand as it stands, a place or a value, where it is already of `type`,
// and otherwise its value converted.
[[nodiscard]] auto AtType(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId operand_id, mir::TypeId type) -> mir::ExprId;

// The same through the conversion LRM 11.8.2 puts on a context-determined
// operand: `operand_id` unchanged when it is already at the propagated type
// `dst_type`, otherwise that conversion interned into `block`.
[[nodiscard]] auto ConvertToPropagatedType(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId operand_id, mir::TypeId dst_type) -> mir::ExprId;

// `index`, naming an entry of an associative array of the index type
// `index_type`, as the array's accesses take one: cast toward the index type
// but keeping each x and z it holds there, since one holding either names no
// entry (LRM 7.8.4).
[[nodiscard]] auto AsIndexExpression(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId index,
    mir::TypeId index_type) -> mir::ExprId;

// Whether `type` is an unpacked array of bytes, of any kind but associative,
// which stands for text wherever the language reads or writes one (LRM 5.9,
// 21.2.1.7, 21.3.3, 21.3.4.3, 21.6): its elements eight two-state bits, signed
// or not, which is every type equivalent to `byte` or `byte unsigned` (LRM
// 6.22.2) and no enumeration. The front end admits text only for elements
// written `byte`, and decides that wherever it checks; a format string the
// program computes it cannot check, and reads every equivalent type alike.
[[nodiscard]] auto IsArrayOfBytes(
    const mir::CompilationUnit& unit, mir::TypeId type) -> bool;

// The type text read into a variable of `variable` is converted at: for an
// unpacked array of bytes the run of bits its characters are, every byte kept,
// whose store then converts it as an assignment does (LRM 5.9), and the
// variable's own type otherwise. The
// variable is one some conversion stores into -- an integral, a real, a string
// or an unpacked array of bytes -- which the front end requires of every output
// of a scan and of `$value$plusargs` (LRM 21.3.4.3, 21.6).
[[nodiscard]] auto TypeReadInto(
    const mir::CompilationUnit& unit, mir::TypeId variable) -> mir::TypeId;

// The characters text `text` holds -- a string, or an unpacked array of bytes
// of any kind -- as the run of bits its stream is, the first character most
// significant (LRM 6.24.3).
[[nodiscard]] auto CharactersOf(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId text)
    -> mir::ExprId;

}  // namespace lyra::lowering::hir_to_mir

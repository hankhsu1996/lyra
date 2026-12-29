#pragma once

#include <cstddef>
#include <optional>
#include <string_view>

#include <slang/ast/Expression.h>
#include <slang/ast/SemanticFacts.h>
#include <slang/ast/expressions/ConversionExpression.h>
#include <slang/ast/expressions/Operator.h>
#include <slang/parsing/KnownSystemName.h>

#include "lyra/hir/array_iterator_method.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/enum_method.hpp"
#include "lyra/hir/inc_dec_op.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/randomization_hook.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/unary_op.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/system_subroutine.hpp"

// Stateless slang -> HIR translators. Each function is a pure 1:1 mapping
// from a slang AST atom to its HIR counterpart, with no recursion and no
// lowering state. They stand apart from the recursive lowering so the
// "encapsulate slang's quirks" concern stays distinct from the "walk the AST
// and produce HIR" concern.
namespace lyra::lowering::ast_to_hir {

auto LowerConversionKind(const slang::ast::ConversionExpression& conversion)
    -> hir::ConversionKind;

auto LowerBinaryOp(slang::ast::BinaryOperator op) -> hir::BinaryOp;

auto LowerUnaryOp(slang::ast::UnaryOperator op) -> hir::UnaryOp;

// LRM 11.4.2: maps slang's inc/dec UnaryOperator values to hir::IncDecOp.
// Throws InternalError if `op` is not one of the four inc/dec variants
// (callers must dispatch on `slang::ast::OpInfo::isLValue(op)` first).
auto LowerSlangIncDecOp(slang::ast::UnaryOperator op) -> hir::IncDecOp;

auto FromSlangSubroutineKind(slang::ast::SubroutineKind k)
    -> support::SystemSubroutineKind;

auto ToHirSubroutineKind(slang::ast::SubroutineKind k) -> hir::SubroutineKind;

// The kind of the scope a subroutine of kind `k` roots (LRM 23.9).
auto ToHirProceduralScopeKind(slang::ast::SubroutineKind k)
    -> hir::ProceduralScopeKind;

auto LowerEnumMethodName(std::string_view name)
    -> std::optional<hir::EnumMethod>;

auto LowerRandomizationHookName(std::string_view name)
    -> std::optional<hir::RandomizationHook>;

auto LowerStringMethodName(std::string_view name)
    -> std::optional<support::BuiltinFn>;

// The `process` methods only a process has (LRM 9.7), which the runtime
// library carries out, so a call names the entry and no per-unit method
// declaration exists. A process has the methods every class has as every
// class object does (LRM 18.6, 18.8, 18.9, 18.13.3 -- 18.13.5), so they have
// no entry here.
auto LowerProcessMethodName(std::string_view name)
    -> std::optional<support::BuiltinFn>;

// The array methods the library carries out as they stand, asking nothing of
// an entry (LRM 7.5, 7.9, 7.10, 7.12.2).
auto LowerArrayMethodName(std::string_view name)
    -> std::optional<support::BuiltinFn>;
// The LRM 7.12 methods that evaluate an expression at each entry, which only
// the layer still holding the `with` clause can state.
auto LowerArrayIteratorMethodName(std::string_view name)
    -> std::optional<hir::ArrayIteratorMethod>;

// The two families whose `delete` has both an empty-the-container form and a
// drop-one-entry form (LRM 7.9.3 / 7.10.2.3) read `argument_count` -- how many
// arguments the source wrote after the receiver -- to say which one it named.
// The source distinguishes them by nothing else, and this is the layer holding
// the source, so every layer below names the operation by its identity rather
// than counting operands itself.
auto LowerQueueMethodName(std::string_view name, std::size_t argument_count)
    -> std::optional<support::BuiltinFn>;

auto LowerAssociativeMethodName(
    std::string_view name, std::size_t argument_count)
    -> std::optional<support::BuiltinFn>;

// LRM 20.8.2 Table 20-4. The standard cross-lists every row with a C standard
// math library function and defines the SV function's behavior to be that
// function's, so which entry a call names is the whole of what separates one
// row from another.
auto LowerRealMathName(slang::parsing::KnownSystemName name)
    -> std::optional<support::BuiltinFn>;

// LRM 20.5 conversions that read a real as an integral value or the reverse.
// `$itor` is not among them: it asks for the LRM 6.12.1 conversion an ordinary
// assignment already performs, so it needs no entry of its own.
auto LowerRealConversionName(slang::parsing::KnownSystemName name)
    -> std::optional<support::BuiltinFn>;

// The lvalue the source wrote where what `expr` stands at is written from
// outside the expression -- an `output` or `inout` actual, the parent's side of
// an output or inout port connection, a member of a pattern being assigned to
// -- and nothing where `expr` is a value. Slang binds such a position as an
// assignment to that lvalue from a placeholder for whatever fills it, under as
// many conversions as take the filler's type to the lvalue's (LRM 13.5, 10.7);
// the placeholder appears nowhere else.
auto ArgLValue(const slang::ast::Expression& expr)
    -> const slang::ast::Expression*;

// The type of what fills the lvalue `expr` stands at, before any conversion to
// the lvalue's own -- the port's or the formal's, the element's of a pattern --
// and nothing where `expr` is a value.
auto TypeFillingArg(const slang::ast::Expression& expr)
    -> const slang::ast::Type*;

// Whether `type` leaves some dimension to the actual, under as many fixed-size
// unpacked dimensions as it sizes: whether a formal of it is an open array
// (LRM 35.5.6.1).
auto HoldsOpenArray(const slang::ast::Type& type) -> bool;

// The actual the source wrote where slang bound `expr` to a formal: the lvalue
// of one written back to, and an open array's under the conversion slang puts
// it to the formal's type by. That type is the type of no value, since the
// formal takes the actual's own shape at the call (LRM 35.5.6.1, 35.6.1.1),
// which is what crosses. Any other actual is `expr` itself.
auto ActualAsWritten(const slang::ast::Expression& expr)
    -> const slang::ast::Expression&;

// What slang's expansion of `lhs op= e` into `Conv(lhs.type) { BinaryOp(op) {
// Conv(common, LValueRef), Conv(common, e) } }` states: the type the binary
// operator is applied at (LRM 11.6.1 Table 11-21, 11.8.1), and the operand
// beside the target as the operator takes it -- `e` brought to that type, or
// `e` itself where the operator sizes its right operand on its own. Slang's
// invariant is at most one Conversion at each wrap site and the target as the
// left operand; an InternalError surfaces if that invariant is ever violated.
struct CompoundExpansion {
  const slang::ast::Type* applied_at;
  const slang::ast::Expression* operand;
};
auto CompoundExpansionOf(const slang::ast::Expression& slang_expanded_rhs)
    -> CompoundExpansion;

// Whether `expr` is `$` standing for no value: the literal, or a parameter
// holding it (LRM 6.20.2.1). The front end gives a name of such a parameter the
// type of `$`, and a member reached through a class handle the type the
// parameter was declared with.
auto IsUnbounded(const slang::ast::Expression& expr) -> bool;

// Whether `type` is numbered by a range: a packed or a fixed-size unpacked
// array (LRM 7.4.1).
auto IsFixedRangeArray(const slang::ast::Type& type) -> bool;

// Whether HIR numbers the indices of `expr`'s value from zero whatever range
// the front end types it with: an array numbered by a range that is no range
// of its own, which the front end settles for each object and which can differ
// between the objects one text builds. Every other value is numbered in HIR as
// the front end numbers it.
auto IsNumberedFromZero(const slang::ast::Expression& expr) -> bool;

}  // namespace lyra::lowering::ast_to_hir

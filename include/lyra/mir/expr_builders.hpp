#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/range_direction.hpp"

namespace lyra::mir {

// A machine integer, written as MIR's own literal. This is the domain a
// runtime entry's count, size, and index operands are in: they are not
// SystemVerilog values, so they carry no declared type.
[[nodiscard]] auto MakeMachineIntLiteral(
    const CompilationUnit& unit, std::int64_t value) -> Expr;

// The same literal, added to `block`.
[[nodiscard]] auto BuildMachineIntLiteral(
    const CompilationUnit& unit, Builder block, std::int64_t value) -> ExprId;

// A count the lowering holds -- a number of bits, of elements -- written as
// such a literal.
[[nodiscard]] auto BuildMachineCount(
    const CompilationUnit& unit, Builder block, std::uint64_t count) -> ExprId;

// A machine word of the bits `bits`.
[[nodiscard]] auto BuildMachineWord(
    const CompilationUnit& unit, Builder block, std::uint64_t bits) -> ExprId;

// A machine integer `op` makes of two machine integers. Where both are
// literals and `op` is arithmetic the machine does without failing -- a sum, a
// difference, a product, each wrapping as the machine's does -- the answer is
// the literal the operation makes.
[[nodiscard]] auto BuildMachineIntBinary(
    const CompilationUnit& unit, Builder block, BinaryOp op, ExprId lhs,
    ExprId rhs) -> ExprId;

// A statement raising `message` as a run-time error of the simulated program
// unless the machine boolean `holds` does, after what `block` holds.
void AppendRunTimeCheck(
    const CompilationUnit& unit, Builder block, ExprId holds,
    std::string message);

// Whether the comparison `op` holds of two machine integers, as a machine
// boolean: a literal where both are.
[[nodiscard]] auto BuildMachineIntComparison(
    const CompilationUnit& unit, Builder block, BinaryOp op, ExprId lhs,
    ExprId rhs) -> ExprId;

// `then_value` where the machine boolean `condition` holds and `else_value`
// otherwise, both machine integers; where `condition` is a literal, the arm it
// picks.
[[nodiscard]] auto BuildMachineIntConditional(
    const CompilationUnit& unit, Builder block, ExprId condition,
    ExprId then_value, ExprId else_value) -> ExprId;

// The greater of two machine integers, and the lesser. Each is read where it
// is compared and where it is the answer, so each is one that evaluates
// nothing -- a literal, or a value held in a local and read.
[[nodiscard]] auto BuildMachineIntMax(
    const CompilationUnit& unit, Builder block, ExprId lhs, ExprId rhs)
    -> ExprId;
[[nodiscard]] auto BuildMachineIntMin(
    const CompilationUnit& unit, Builder block, ExprId lhs, ExprId rhs)
    -> ExprId;

// `parts`, each a value of `element`, as one array operand of an entry, and
// `numbers`, machine integers, as one.
[[nodiscard]] auto BuildMachineArray(
    const CompilationUnit& unit, Builder block, TypeId element,
    std::vector<ExprId> parts) -> ExprId;
[[nodiscard]] auto BuildMachineIntArray(
    const CompilationUnit& unit, Builder block, std::vector<ExprId> numbers)
    -> ExprId;

// The range of one unpacked dimension as a program states it: its bounds, each
// a machine integer the declaration fixes or the run computes, and the way it
// runs, which its type alone answers.
struct DimensionRange {
  DimensionRange(
      ExprId left_bound, ExprId right_bound, support::RangeDirection runs)
      : left(left_bound), right(right_bound), direction(runs) {
  }

  ExprId left;
  ExprId right;
  support::RangeDirection direction;
};

// The ranges of an array's unpacked dimensions, outermost first, as the operand
// an entry addressing the array by its indices takes: machine integers, each
// dimension's left bound, its right and its increment (LRM 20.7).
[[nodiscard]] auto BuildDimensionRanges(
    const CompilationUnit& unit, Builder block,
    std::span<const DimensionRange> dimensions) -> ExprId;

// The bits of `value` in the form a value of `integral` holds them: one word
// per 64 bits of its width with the bits above it cleared, and no unknown plane
// unless the type has one. Two spellings of one value come out as the same
// words, and a consumer never reads bits the type does not have.
[[nodiscard]] auto CanonicalIntegralConstant(
    const IntegralType& integral, const IntegralConstant& value)
    -> IntegralConstant;

// `value` at `type`, a value fixed before the program runs: the unit holds it
// once, and an occurrence names that entry, which a read reads as any other
// value of the type.
[[nodiscard]] auto MakeConstantRef(
    const CompilationUnit& unit, TypeId type, ConstantValue value) -> Expr;

// An integral constant at `type`: the unit holds it once, among the constants
// it was written with, and an occurrence names that entry. The bits are brought
// to the canonical form the pool keys on first, so two spellings of one value
// are one entry.
[[nodiscard]] auto MakeIntegralLiteral(
    const CompilationUnit& unit, TypeId type, const IntegralConstant& value)
    -> Expr;

// The library record the static datum `key` is.
[[nodiscard]] auto StaticDataTypeOf(
    const CompilationUnit& unit, const StaticDataKey& key) -> TypeId;

// The address of the static datum `key`, as a value the program holds before
// it runs.
[[nodiscard]] auto StaticDataAddress(
    const CompilationUnit& unit, const StaticDataKey& key) -> PointerValue;

// The address of the library's record of where `piece` was written (LRM
// 20.10), a static datum of the unit, as a value the program holds before it
// runs. A piece that is none is a producer that lost one, since an operation
// the design wrote has one.
[[nodiscard]] auto SourceLocationAddress(
    const CompilationUnit& unit, source::SpanId piece) -> PointerValue;

// Where among the positions each object holds of the text a bind directive
// wrote into it `piece` lies, which it may have written apart for each object
// (LRM 23.11); none where every object built from the unit's text shares where
// `piece` was written.
[[nodiscard]] auto SuppliedPositionIndex(
    const CompilationUnit& unit, source::SpanId piece)
    -> std::optional<std::size_t>;

// Every piece of source whose record `unit` names, in the order the unit first
// named it: what the build defines beside the body's code, which only declares
// each, so where those pieces lie changes no code.
[[nodiscard]] auto SourceLocationPieces(const CompilationUnit& unit)
    -> std::vector<source::SpanId>;

// The unit defining the record of where each of `pieces` lies, by `positions`,
// for the body `body_name` of the unit `unit_name` whose code names them. It is
// made from those three alone, never from the code, so a build that took the
// code from an earlier one makes it the same way.
[[nodiscard]] auto SourceLocationUnit(
    std::string unit_name, std::string body_name,
    std::span<const source::SpanId> pieces,
    const source::PresumedLocs& positions) -> CompilationUnit;

// The address `address` names, data the program holds before it runs, through
// which it is only read, each step added to `into`, a builder or a rebuild.
template <typename Into>
[[nodiscard]] auto BuildDataAddress(
    const CompilationUnit& unit, PointerValue address, Into& into) -> ExprId {
  const ExprId named = into.Add(
      Expr{
          .data = ReferenceExpr{.target = std::move(address.to)},
          .type = address.type});
  return into.Add(MakeAddressOfExpr(
      named, unit.types.Intern(
                 Type{PointerType{
                     .pointee = address.type,
                     .ownership = PointerOwnership::kBorrowed,
                     .mutability = support::Mutability::kReadOnly}})));
}

// The address of `constant`, a constant of the unit, each step added to
// `into`.
template <typename Into>
[[nodiscard]] auto BuildConstantAddress(
    const CompilationUnit& unit, ConstantId constant, Into& into) -> ExprId {
  return BuildDataAddress(
      unit,
      PointerValue{
          .to = ConstantRef{.constant = constant},
          .type = unit.constants.Get(constant).type},
      into);
}

// The constant whose address `operand`, an expression of `block`, is; none
// where it is no such address.
[[nodiscard]] inline auto ConstantAddressedBy(
    const Block& block, ExprId operand) -> std::optional<ConstantId> {
  const auto* address =
      std::get_if<AddressOfExpr>(&block.exprs.Get(operand).data);
  const auto* named =
      address != nullptr
          ? std::get_if<ReferenceExpr>(&block.exprs.Get(address->operand).data)
          : nullptr;
  const auto* constant =
      named != nullptr ? std::get_if<ConstantRef>(&named->target) : nullptr;
  return constant != nullptr ? std::optional{constant->constant} : std::nullopt;
}

// Where `piece` was written, as the value of the library's location type, each
// step added to `into`: the body's own record of it, or, for a piece of text a
// bind directive wrote into the object (LRM 23.11), which it may have written
// apart for each object, the record the object holds, read through what
// `read_positions` answers of the object when asked.
template <typename Into, typename ReadPositions>
[[nodiscard]] auto BuildSourceLocation(
    const CompilationUnit& unit, source::SpanId piece,
    ReadPositions read_positions, Into& into) -> ExprId {
  const std::optional<SuppliedPositions>& supplied = unit.supplied_positions;
  const std::optional<std::size_t> index = SuppliedPositionIndex(unit, piece);
  if (!supplied.has_value() || !index.has_value()) {
    return into.Add(
        Expr{
            .data =
                CastExpr{
                    .operand = BuildDataAddress(
                        unit, SourceLocationAddress(unit, piece), into)},
            .type = unit.builtins.source_location});
  }
  const TypeId entries_type =
      SuppliedPositionsType(unit.types, supplied->pieces.size());
  const ExprId entries =
      into.Add(MakeDerefExpr(read_positions(), entries_type));
  const ExprId at =
      into.Add(MakeMachineIntLiteral(unit, static_cast<std::int64_t>(*index)));
  const TypeId record_address =
      unit.types.Get(entries_type).Get<MachineArrayType>().element;
  const ExprId entry = into.Add(MakeIndexExpr(entries, at, record_address));
  const ExprId address = into.Add(MakeCopyExpr(entry, record_address));
  return into.Add(
      Expr{
          .data = CastExpr{.operand = address},
          .type = unit.builtins.source_location});
}

// No place, as the value of the library's location type, each step added to
// `into`: what an operation that was handed none hands on, so what it fails at
// is reported at the place already bound.
template <typename Into>
[[nodiscard]] auto BuildNoSourceLocation(
    const CompilationUnit& unit, Into& into) -> ExprId {
  const ExprId no_record = into.Add(
      Expr{
          .data = NullLiteral{},
          .type = unit.types.Intern(
              Type{PointerType{
                  .pointee = unit.builtins.source_location_record,
                  .ownership = PointerOwnership::kBorrowed,
                  .mutability = support::Mutability::kReadOnly}})});
  return into.Add(
      Expr{
          .data = CastExpr{.operand = no_record},
          .type = unit.builtins.source_location});
}

// A value of `type` whose bits are `value`, added to `block`: that constant,
// or, where the type is too large for a frame and the value is one scalar
// above a few bits, the extension of the constant those bits are.
[[nodiscard]] auto BuildIntegralLiteral(
    const CompilationUnit& unit, Builder block, TypeId type,
    const IntegralConstant& value) -> ExprId;

// The library's opening of the class handle `handle`, answering a pointer to
// the object it names as `viewed_as`.
[[nodiscard]] auto MakeObjectOfCall(
    const CompilationUnit& unit, ExprId handle, TypeId viewed_as) -> Expr;

// The entry that carries `entry` out over a value of type `over`. An entry the
// source states over values of several kinds names the one over integral
// values alone where `over` is integral, or the one over queues alone where it
// is a queue, and every other entry is itself.
[[nodiscard]] auto EntryOver(
    const CompilationUnit& unit, support::BuiltinFn entry, TypeId over)
    -> support::BuiltinFn;

// The three ways an operation over values is stated: an operator a target
// applies to two values of one type or to one, and a call to the runtime entry
// that performs it. Each answers with the constant the operation evaluates to
// where it is an operation over integral values and every operand is fixed
// before the program runs (LRM 11.2.1), and with the operation itself
// otherwise. An entry generic over the type it answers with is called at
// `result_type`, and a call of `stated` names the entry over the kind of value
// its first operand is.
[[nodiscard]] auto MakeBinary(
    const CompilationUnit& unit, const Block& block, BinaryOp op, ExprId lhs,
    ExprId rhs, TypeId result_type) -> Expr;
[[nodiscard]] auto MakeUnary(
    const CompilationUnit& unit, const Block& block, UnaryOp op, ExprId operand,
    TypeId result_type) -> Expr;
[[nodiscard]] auto MakeBuiltinCall(
    const CompilationUnit& unit, const Block& block, support::BuiltinFn stated,
    std::optional<ExprId> receiver, std::vector<ExprId> arguments,
    TypeId result_type) -> Expr;
// The same where the callee states more than its receiver: the part it names,
// and the type it is called at.
[[nodiscard]] auto MakeBuiltinCall(
    const CompilationUnit& unit, const Block& block, support::BuiltinFn stated,
    std::optional<ExprId> receiver, std::optional<CallPart> part,
    std::vector<TypeId> type_arguments, std::vector<ExprId> arguments,
    TypeId result_type) -> Expr;

// Hands `callee`, called with `arguments`, the running simulation where the
// entry it names is declared to take it, and leaves the call as it is where it
// is not: right after the object the entry acts on, or, for an entry acting on
// none, first -- as the object itself of one that is the simulation's own
// method.
void HandRuntime(
    const CompilationUnit& unit, Builder block, Direct& callee,
    std::vector<ExprId>& arguments);

// A call of the library entry `callee` names, answering `type`, with
// `arguments` everything the entry takes but the running simulation.
[[nodiscard]] auto MakeRuntimeCall(
    const CompilationUnit& unit, Builder block, Direct callee,
    std::vector<ExprId> arguments, TypeId type) -> Expr;

// `operand` held to `type`, which lays a value out as the operand's own type
// does -- an enumeration and its base (LRM 6.19.3, 6.24.1), a reference or a
// pointer and one to the same referent read-only (LRM 13.5.2, Annex H.8.7) --
// so the value already fits, and only what the program holds it to be changes.
[[nodiscard]] auto MakeSameRepresentationCast(
    const CompilationUnit& unit, const Block& block, ExprId operand,
    TypeId type) -> Expr;

// `operand`, an integral value, as a value of the integral type `type`. A
// representation is all an integral type says -- width, signedness and state
// domain -- and an enumeration (LRM 6.19.3) shares its base's while being a
// type of its own. Two types that differ in it are a reshape of the bits; two
// that agree hold the same bits, and only the type the program holds the value
// to be changes.
[[nodiscard]] auto MakeIntegralConversion(
    const CompilationUnit& unit, const Block& block, ExprId operand,
    TypeId type) -> Expr;

// 2-state signed 32-bit constant, typed `int` (LRM 6.11.1).
[[nodiscard]] auto BuildIntLiteral(
    const CompilationUnit& unit, Builder block, std::int64_t value) -> ExprId;

// 4-state signed 32-bit constant, typed `integer` (LRM 6.11.1), for an operand
// that meets an `integer` value and has to share its state domain.
[[nodiscard]] auto BuildIntegerLiteral(
    const CompilationUnit& unit, Builder block, std::int64_t value) -> ExprId;

// 1-bit unsigned 2-state constant. The value a boolean fold yields when it has
// nothing to fold, and the constant a synthesized flag is seeded with.
[[nodiscard]] auto BuildBit1Literal(
    const CompilationUnit& unit, Builder block, bool value) -> ExprId;

// Whether the tagged union `tagged`, a place or its value, holds the member
// `required` names (LRM 7.3.2), as a machine boolean added to `block`. A
// discriminant is set only by building a tagged value, so it carries no x or z
// and is compared as an integer is; bits are compared with the member's
// position by `compare`, one of the equalities a case statement compares an
// item by (LRM 12.5), so that under `case` a tag with an unknown bit names no
// member.
[[nodiscard]] auto BuildTagNamesMember(
    const CompilationUnit& unit, Builder block, ExprId tagged,
    const TagRequirement& required, support::BuiltinFn compare) -> ExprId;

}  // namespace lyra::mir

#include "lyra/lowering/hir_to_mir/expression/evaluation_domain.hpp"

#include <cstdint>
#include <expected>
#include <functional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/unary_op.hpp"
#include "lyra/lowering/hir_to_mir/bitstream.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/concatenation.hpp"
#include "lyra/lowering/hir_to_mir/expression/bit_values.hpp"
#include "lyra/lowering/hir_to_mir/expression/enum_method.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/enum_table.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The control bits the runtime counts under, as a value of their own: the
// values counted laid out one per bit position, in the order the bit planes
// give them, and over again into any position left. LRM 20.9 spells the same
// set as an argument list of any length, which no single runtime entry can
// take.
auto BuildControlBits(
    const mir::CompilationUnit& unit, mir::Builder block, BitValues counted)
    -> mir::ExprId {
  struct Planes {
    bool value;
    bool state;
  };
  std::vector<Planes> named;
  for (const bool state : {false, true}) {
    for (const bool value : {false, true}) {
      if (counted.Has(value, state)) {
        named.push_back({.value = value, .state = state});
      }
    }
  }
  if (named.empty()) {
    throw InternalError(
        "BuildControlBits: a count names no value to count, which LRM 20.9 "
        "does not let a call write");
  }
  std::uint64_t value_word = 0;
  std::uint64_t state_word = 0;
  for (unsigned position = 0; position < mir::kBitValueCount; ++position) {
    const Planes& planes = named[position % named.size()];
    value_word |= std::uint64_t{planes.value} << position;
    state_word |= std::uint64_t{planes.state} << position;
  }
  return mir::BuildIntegralLiteral(
      unit, block, mir::BitCountControlType(unit.types),
      mir::IntegralConstant{
          .value_words = {value_word}, .state_words = {state_word}});
}

}  // namespace

auto ConcreteDomain::Add(Value value) const -> Operand {
  return frame_.Builder().Add(std::move(value));
}

auto ConcreteDomain::Evaluated(Operand operand) -> mir::ExprId {
  return operand;
}

auto ConcreteDomain::Get(Operand operand) const -> Value {
  return frame_.Builder().Get(operand);
}

auto ConcreteDomain::TypeOf(Operand operand) const -> mir::TypeId {
  return frame_.Builder().Get(operand).type;
}

// The operand arrives as an expression rather than an id because an operator
// that names nothing answers with it, and interning it first would leave a
// node nothing reaches.
auto ConcreteDomain::Unary(hir::UnaryOp op, Value operand, mir::TypeId type)
    const -> diag::Result<Value> {
  const mir::CompilationUnit& unit = *unit_;
  mir::Builder block = frame_.Builder();
  const auto apply = [&](mir::UnaryOp value_op) {
    return mir::MakeUnary(
        unit, block.Body(), value_op, block.Add(std::move(operand)), type);
  };
  // LRM 11.4.9: a reduction is an operation over the operand's bits, which a
  // library performs and no target spells as an operator on a value.
  const auto reduce = [&](support::BuiltinFn entry) {
    return mir::MakeBuiltinCall(
        unit, block.Body(), entry, block.Add(std::move(operand)), {}, type);
  };
  switch (op) {
    // Unary plus leaves its operand's value unchanged (LRM 11.4.3), so the
    // expression it names is the operand itself.
    case hir::UnaryOp::kPlus:
      return operand;
    case hir::UnaryOp::kMinus:
      return apply(mir::UnaryOp::kMinus);
    case hir::UnaryOp::kBitwiseNot:
      return apply(mir::UnaryOp::kBitwiseNot);
    // LRM 11.4.7 negates the operand's truth, and a real (LRM 11.3.1) or a
    // handle (LRM 6.14, 8.4) has one as well as an integral value does.
    case hir::UnaryOp::kLogicalNot:
      return mir::MakeUnary(
          unit, block.Body(), mir::UnaryOp::kLogicalNot,
          BuildTruth(unit, block, block.Add(std::move(operand))), type);
    case hir::UnaryOp::kReductionAnd:
      return reduce(support::BuiltinFn::kReductionAnd);
    case hir::UnaryOp::kReductionOr:
      return reduce(support::BuiltinFn::kReductionOr);
    case hir::UnaryOp::kReductionXor:
      return reduce(support::BuiltinFn::kReductionXor);
    case hir::UnaryOp::kReductionNand:
      return reduce(support::BuiltinFn::kReductionNand);
    case hir::UnaryOp::kReductionNor:
      return reduce(support::BuiltinFn::kReductionNor);
    case hir::UnaryOp::kReductionXnor:
      return reduce(support::BuiltinFn::kReductionXnor);
  }
  throw InternalError("ConcreteDomain::Unary: unknown HIR UnaryOp");
}

auto ConcreteDomain::Binary(
    hir::BinaryOp op, Operand lhs, Operand rhs, mir::TypeId type) const
    -> diag::Result<Value> {
  return BuildMirBinaryExpr(*unit_, frame_.Builder(), op, lhs, rhs, type);
}

auto ConcreteDomain::Negated(Predicate predicate) const -> Predicate {
  return hir_to_mir::Negated(*unit_, std::move(predicate));
}

auto ConcreteDomain::Series(std::vector<Predicate> terms) const -> Predicate {
  return SeriesPredicate(*unit_, std::move(terms));
}

auto ConcreteDomain::Search(
    SettledBy rule, std::span<const Predicate> terms, mir::TypeId type) const
    -> diag::Result<Value> {
  auto answer = BuildSearch(*unit_, frame_, rule, terms, type);
  if (!answer) return std::unexpected(std::move(answer.error()));
  return frame_.Builder().Get(*answer);
}

auto ConcreteDomain::Select(
    std::span<const SelectionArm> arms, const Evaluation& otherwise,
    mir::TypeId type) const -> diag::Result<Value> {
  return BuildSelection(*unit_, frame_, arms, otherwise, type);
}

auto ConcreteDomain::Block(
    const std::function<diag::Result<Operand>(const WalkFrame&)>& steps) const
    -> diag::Result<Value> {
  BlockBuilder block(frame_);
  auto last = steps(block.Frame());
  if (!last) return std::unexpected(std::move(last.error()));
  return block.Build(*last);
}

auto ConcreteDomain::Held(Operand operand) const -> Operand {
  return EvaluatedOnce(frame_, operand);
}

auto ConcreteDomain::Condition(Operand operand) const -> Operand {
  return ReduceToCondition(*unit_, frame_.Builder(), operand);
}

auto ConcreteDomain::Chosen(
    Operand condition, Operand if_true, Operand otherwise) const -> Operand {
  mir::Builder block = frame_.Builder();
  return block.Add(
      mir::Expr{
          .data =
              mir::ConditionalExpr{
                  .condition = condition,
                  .then_value = if_true,
                  .else_value = otherwise},
          .type = block.Get(if_true).type});
}

auto ConcreteDomain::AnyOf(
    std::span<const Operand> tests, mir::TypeId type) const -> Operand {
  return AccumulateMirLogicalOr(
      *unit_, frame_.Builder(), frame_.bindings->DeclareAnonymous(type), type,
      tests);
}

auto ConcreteDomain::AllOf(
    std::span<const Operand> tests, mir::TypeId type) const -> Operand {
  return BuildMirLogicalAnd(*unit_, frame_.Builder(), type, tests);
}

auto ConcreteDomain::AtType(Operand operand, mir::TypeId type) const
    -> diag::Result<Operand> {
  return ConvertToType(*unit_, frame_.Builder(), operand, type);
}

auto ConcreteDomain::Null(mir::TypeId type) -> diag::Result<Value> {
  return mir::Expr{.data = mir::NullLiteral{}, .type = type};
}

auto ConcreteDomain::Convert(
    hir::ConversionKind kind, Operand operand, mir::TypeId type,
    source::SpanId span) const -> diag::Result<Value> {
  const mir::CompilationUnit& unit = *unit_;
  mir::Builder block = frame_.Builder();
  // A bit-stream cast reads its operand where it lies, which a structure's own
  // method borrows there (LRM 6.24.3); every other conversion takes its value.
  const auto value = [&] { return block.AsValue(unit.types, operand); };
  switch (kind) {
    case hir::ConversionKind::kPropagated:
      return BuildPropagatedConversion(unit, block, value(), type);
    // An assignment extends its right-hand side by that side's own signedness
    // (LRM 11.8.3), a cast converts the operand to the casting type without
    // restating its signedness first, and a const cast converts its operand to
    // its own type (LRM 6.24.1), so all three take the widening every
    // non-propagated context takes.
    case hir::ConversionKind::kImplicit:
    case hir::ConversionKind::kExplicit:
    case hir::ConversionKind::kConstCast:
      return BuildValueConversion(unit, block, value(), type);
    // LRM 6.24.3 reinterprets the operand as a bit stream and repacks it into
    // the casting type, which is a different operation from reshaping one
    // value's representation into another's -- the operand and the result need
    // not even be the same kind of value. The clause states it in two steps and
    // this is those two steps.
    case hir::ConversionKind::kBitstreamCast: {
      auto packed = BuildToBitstream(unit, block, operand, span);
      if (!packed) return std::unexpected(std::move(packed.error()));
      return block.Get(BuildFromBitstreamCast(unit, frame_, *packed, type));
    }
    // LRM 11.4.14 streaming operators, which slang marks as a conversion when
    // one feeds an assignment. The operand is already the stream the operator
    // built, so what is left is the target's own half of the clause: widen to
    // what it takes, then read the bits back as a value of it.
    case hir::ConversionKind::kStreamingConcat:
      return block.Get(BuildFromStreamAssigned(unit, frame_, value(), type));
    case hir::ConversionKind::kCondition:
      return block.Get(ConditionAsBit(unit, block, value()));
  }
  throw InternalError("ConcreteDomain::Convert: unknown hir::ConversionKind");
}

auto ConcreteDomain::ValueConversion(Operand operand, mir::TypeId type) const
    -> diag::Result<Value> {
  return BuildValueConversion(*unit_, frame_.Builder(), operand, type);
}

auto ConcreteDomain::JoinBits(std::span<const Operand> parts) const
    -> diag::Result<Operand> {
  return BuildBitsJoin(*unit_, frame_, parts);
}

auto ConcreteDomain::ReplicateBits(Operand run, mir::TypeId type) const
    -> diag::Result<Value> {
  return mir::MakeBuiltinCall(
      *unit_, frame_.Builder().Body(), support::BuiltinFn::kReplicateBits, run,
      {}, type);
}

auto ConcreteDomain::ReversedBlocks(
    Operand stream, std::uint64_t block_bits) const -> Value {
  mir::Builder block = frame_.Builder();
  return block.Get(BuildReorderedStream(*unit_, block, stream, block_bits));
}

auto ConcreteDomain::Constant(
    const mir::IntegralConstant& value, mir::TypeId type) const -> Value {
  mir::Builder block = frame_.Builder();
  return block.Get(mir::BuildIntegralLiteral(*unit_, block, type, value));
}

auto ConcreteDomain::Integer(std::int64_t value) const -> Operand {
  return mir::BuildIntLiteral(*unit_, frame_.Builder(), value);
}

auto ConcreteDomain::CountBits(Operand value, BitValues counted) const
    -> Operand {
  mir::Builder block = frame_.Builder();
  return BuildBitCount(
      *unit_, block, value, BuildControlBits(*unit_, block, counted));
}

// Every value type answers whether it holds an unknown bit on its own, so
// nothing is counted.
auto ConcreteDomain::AnyUnknown(Operand value) const -> Operand {
  return BuildUnknownTest(*unit_, frame_.Builder(), value);
}

auto ConcreteDomain::MemberName(Operand value, mir::TypeId enumeration) const
    -> Value {
  return BuildEnumNameCallExpr(*unit_, frame_.Builder(), value, enumeration);
}

auto ConcreteDomain::SteppedMember(
    StepDirection step, Operand value, Operand count,
    mir::TypeId enumeration) const -> Value {
  mir::Builder block = frame_.Builder();
  const auto entry = [&] {
    switch (step) {
      case StepDirection::kNext:
        return support::BuiltinFn::kEnumerationNext;
      case StepDirection::kPrev:
        return support::BuiltinFn::kEnumerationPrev;
    }
    throw InternalError("ConcreteDomain::SteppedMember: unknown step");
  }();
  const mir::ExprId places = BuildToInt64Call(*unit_, block, count);
  return mir::MakeCallExpr(
      mir::Direct{
          .target = entry,
          .receiver = mir::BuildEnumMemberTable(*unit_, block, enumeration)},
      {block.AsValue(unit_->types, value), places}, enumeration);
}

}  // namespace lyra::lowering::hir_to_mir

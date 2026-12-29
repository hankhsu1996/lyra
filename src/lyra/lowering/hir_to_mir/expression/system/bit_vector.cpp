#include "lyra/lowering/hir_to_mir/expression/system/bit_vector.hpp"

#include <expected>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/bit_values.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The value the least significant bit of a constant holds.
auto LowestBitOf(const hir::IntegralConstant& constant) -> BitValues {
  const bool state =
      constant.state_kind == hir::IntegralStateKind::kFourState &&
      !constant.state_words.empty() &&
      (constant.state_words.front() & 1U) != 0U;
  return BitValues::Of((constant.value_words.front() & 1U) != 0U, state);
}

// The values a `$countbits` call names, each control argument contributing its
// least significant bit (LRM 20.9), which is where an argument wider than one
// bit carries the control bit it stands for: those known before the run, and
// the arguments whose bit only the run computes.
struct ControlBits {
  BitValues known;
  std::vector<hir::ExprId> computed;
};

auto ControlBitsOf(
    const base::Arena<hir::Expr, hir::ExprId>& hir_exprs,
    std::span<const hir::ExprId> controls) -> ControlBits {
  ControlBits bits;
  for (const hir::ExprId control : controls) {
    // A control bit known before the run is a literal the source wrote or a
    // constant the front end settled.
    const hir::ExprData& arg = hir_exprs.Get(control).data;
    const hir::IntegralConstant* known = nullptr;
    if (const auto* constant = std::get_if<hir::ConstantExpr>(&arg)) {
      known = std::get_if<hir::IntegralConstant>(&constant->value.data);
    } else if (const auto* primary = std::get_if<hir::PrimaryExpr>(&arg)) {
      const auto* literal = std::get_if<hir::IntegerLiteral>(&primary->data);
      known = literal == nullptr ? nullptr : &literal->value;
    }
    if (known == nullptr) {
      bits.computed.push_back(control);
    } else {
      bits.known.Add(LowestBitOf(*known));
    }
  }
  return bits;
}

// `$countbits` of `value` where the run computes some control bit: the sum,
// over the values a bit can hold, of how many bits of `value` hold that one
// where a control names it. A bit holds one value, so none is counted twice
// however often a value is named.
template <ValueLowerer Lowerer>
auto LowerCountByComputedControls(
    Lowerer& lowerer, const WalkFrame& frame, hir::ExprId value,
    const ControlBits& controls) -> diag::Result<ValueOf<Lowerer>> {
  using Operand = OperandOf<Lowerer>;
  return lowerer.DomainAt(frame).Block(
      [&](const WalkFrame& steps) -> diag::Result<Operand> {
        const auto domain = lowerer.DomainAt(steps);
        const mir::CompilationUnit& unit = lowerer.Owner().Unit();
        auto counted = LowerAndAddNamed(lowerer, steps, value);
        if (!counted) return std::unexpected(std::move(counted.error()));
        const Operand held = domain.Held(*counted);

        const mir::TypeId one_bit = mir::PackedVectorOf(
            unit.types, 1, mir::IntegralStateKind::kFourState);
        std::vector<Operand> control_bits;
        control_bits.reserve(controls.computed.size());
        for (const hir::ExprId control : controls.computed) {
          auto whole = LowerAndAddOperand(lowerer, steps, control);
          if (!whole) return std::unexpected(std::move(whole.error()));
          auto lowest = domain.AtType(*whole, one_bit);
          if (!lowest) return std::unexpected(std::move(lowest.error()));
          control_bits.push_back(*lowest);
        }
        auto joined = domain.JoinBits(control_bits);
        if (!joined) return std::unexpected(std::move(joined.error()));
        const Operand named = domain.Held(*joined);

        Operand total = domain.Integer(0);
        for (const bool state : {false, true}) {
          for (const bool bit : {false, true}) {
            const BitValues one = BitValues::Of(bit, state);
            Operand count = domain.CountBits(held, one);
            if (!controls.known.Has(bit, state)) {
              count = domain.Chosen(
                  domain.Condition(domain.CountBits(named, one)), count,
                  domain.Integer(0));
            }
            auto sum = domain.Binary(
                hir::BinaryOp::kAdd, total, count, unit.builtins.int_type);
            if (!sum) return std::unexpected(std::move(sum.error()));
            total = domain.Add(*std::move(sum));
          }
        }
        return total;
      });
}

}  // namespace

template <ValueLowerer Lowerer>
auto LowerBitVectorSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const support::BitVectorSystemSubroutineInfo& info)
    -> diag::Result<ValueOf<Lowerer>> {
  using Operand = OperandOf<Lowerer>;
  // Every one of these asks about its value, handed as it stands;
  // $countbits (LRM 20.9) follows it with control bits and the rest take
  // nothing more. None of them elides.
  const std::vector<hir::ExprId> operands = RequiredOperands(call);
  const ControlBits controls =
      ControlBitsOf(lowerer.HirExprs(), std::span{operands}.subspan(1));
  if (!controls.computed.empty()) {
    return LowerCountByComputedControls(lowerer, frame, operands[0], controls);
  }

  auto value = LowerAndAddNamed(lowerer, frame, operands[0]);
  if (!value) {
    return std::unexpected(std::move(value.error()));
  }
  const auto domain = lowerer.DomainAt(frame);
  const auto ones = [&]() -> Operand {
    return domain.CountBits(*value, BitValues::Of(true, false));
  };
  const auto ones_against_one =
      [&](hir::BinaryOp op) -> diag::Result<ValueOf<Lowerer>> {
    const Operand count = ones();
    return domain.Binary(
        op, count, domain.Integer(1), lowerer.Owner().Unit().builtins.bit1);
  };
  switch (info.function) {
    case support::BitVectorFunction::kCountBits:
      return domain.Get(domain.CountBits(*value, controls.known));
    case support::BitVectorFunction::kCountOnes:
      return domain.Get(ones());
    case support::BitVectorFunction::kOneHot:
      return ones_against_one(hir::BinaryOp::kEquality);
    case support::BitVectorFunction::kOneHot0:
      return ones_against_one(hir::BinaryOp::kLessEqual);
    case support::BitVectorFunction::kIsUnknown:
      return domain.Get(domain.AnyUnknown(*value));
  }
  throw InternalError(
      "LowerBitVectorSystemSubroutineCall: unknown bit vector function");
}

template auto LowerBitVectorSystemSubroutineCall(
    ProcessLowerer&, WalkFrame, const hir::CallExpr&,
    const support::BitVectorSystemSubroutineInfo&) -> diag::Result<mir::Expr>;
template auto LowerBitVectorSystemSubroutineCall(
    const StructuralScopeLowerer&, WalkFrame, const hir::CallExpr&,
    const support::BitVectorSystemSubroutineInfo&) -> diag::Result<mir::Expr>;
template auto LowerBitVectorSystemSubroutineCall(
    const ConstraintLowerer&, WalkFrame, const hir::CallExpr&,
    const support::BitVectorSystemSubroutineInfo&)
    -> diag::Result<SymbolicValue>;

}  // namespace lyra::lowering::hir_to_mir

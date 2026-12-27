#include "lyra/lowering/hir_to_mir/expression/system/bit_vector.hpp"

#include <expected>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/bit_values.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/mir/expr.hpp"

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

// The values a `$countbits` call names. Each control argument contributes its
// least significant bit (LRM 20.9), which is where an argument wider than one
// bit carries the control bit it stands for.
template <ValueLowerer Lowerer>
auto NamedByControlArguments(
    const Lowerer& lowerer, std::span<const hir::ExprId> controls,
    source::SpanId span) -> diag::Result<BitValues> {
  const auto& hir_exprs = lowerer.HirExprs();
  BitValues named;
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
      return diag::Fail(
          span, diag::DiagCode::kUnsupportedSubroutineArgument,
          "'$countbits' with a control bit the running simulation computes is "
          "not yet supported");
    }
    named.Add(LowestBitOf(*known));
  }
  return named;
}

}  // namespace

template <ValueLowerer Lowerer>
auto LowerBitVectorSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const support::BitVectorSystemSubroutineInfo& info, source::SpanId span)
    -> diag::Result<ValueOf<Lowerer>> {
  using Operand = OperandOf<Lowerer>;
  // Every one of these asks about its value, handed as it stands;
  // $countbits (LRM 20.9) follows it with control bits and the rest take
  // nothing more. None of them elides.
  const std::vector<hir::ExprId> operands = RequiredOperands(call);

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
    case support::BitVectorFunction::kCountBits: {
      auto named = NamedByControlArguments(
          lowerer, std::span{operands}.subspan(1), span);
      if (!named) {
        return std::unexpected(std::move(named.error()));
      }
      return domain.Get(domain.CountBits(*value, *named));
    }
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
    const support::BitVectorSystemSubroutineInfo&, source::SpanId)
    -> diag::Result<mir::Expr>;
template auto LowerBitVectorSystemSubroutineCall(
    const StructuralScopeLowerer&, WalkFrame, const hir::CallExpr&,
    const support::BitVectorSystemSubroutineInfo&, source::SpanId)
    -> diag::Result<mir::Expr>;
template auto LowerBitVectorSystemSubroutineCall(
    const ConstraintLowerer&, WalkFrame, const hir::CallExpr&,
    const support::BitVectorSystemSubroutineInfo&, source::SpanId)
    -> diag::Result<SymbolicValue>;

}  // namespace lyra::lowering::hir_to_mir

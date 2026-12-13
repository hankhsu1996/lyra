#pragma once

#include <utility>

namespace lyra::hir {

enum class BinaryOp {
  kAdd,
  kSub,
  kMul,
  kDiv,
  kMod,
  kPower,
  kBitwiseAnd,
  kBitwiseOr,
  kBitwiseXor,
  kBitwiseXnor,
  kEquality,
  kInequality,
  kCaseEquality,
  kCaseInequality,
  kWildcardEquality,
  kWildcardInequality,
  kGreaterEqual,
  kGreaterThan,
  kLessEqual,
  kLessThan,
  kLogicalAnd,
  kLogicalOr,
  kLogicalImplication,
  kLogicalEquivalence,
  kLogicalShiftLeft,
  kLogicalShiftRight,
  kArithmeticShiftLeft,
  kArithmeticShiftRight,
};

// Whether `op` leaves its right operand unevaluated where its left one decides
// it (LRM 11.4.7).
constexpr auto SkipsAnOperand(BinaryOp op) -> bool {
  switch (op) {
    case BinaryOp::kLogicalAnd:
    case BinaryOp::kLogicalOr:
    case BinaryOp::kLogicalImplication:
      return true;
    case BinaryOp::kAdd:
    case BinaryOp::kSub:
    case BinaryOp::kMul:
    case BinaryOp::kDiv:
    case BinaryOp::kMod:
    case BinaryOp::kPower:
    case BinaryOp::kBitwiseAnd:
    case BinaryOp::kBitwiseOr:
    case BinaryOp::kBitwiseXor:
    case BinaryOp::kBitwiseXnor:
    case BinaryOp::kEquality:
    case BinaryOp::kInequality:
    case BinaryOp::kCaseEquality:
    case BinaryOp::kCaseInequality:
    case BinaryOp::kWildcardEquality:
    case BinaryOp::kWildcardInequality:
    case BinaryOp::kGreaterEqual:
    case BinaryOp::kGreaterThan:
    case BinaryOp::kLessEqual:
    case BinaryOp::kLessThan:
    case BinaryOp::kLogicalEquivalence:
    case BinaryOp::kLogicalShiftLeft:
    case BinaryOp::kLogicalShiftRight:
    case BinaryOp::kArithmeticShiftLeft:
    case BinaryOp::kArithmeticShiftRight:
      return false;
  }
  std::unreachable();
}

}  // namespace lyra::hir

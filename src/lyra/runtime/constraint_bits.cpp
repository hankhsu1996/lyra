#include "lyra/runtime/constraint_bits.hpp"

#include <cstddef>
#include <cstdint>
#include <span>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/constraint_term.hpp"

namespace lyra::runtime {

namespace {

auto ConstantBits(std::span<const std::uint64_t> words, std::uint32_t width)
    -> CircuitBits {
  constexpr std::uint32_t kWordBits = 64;
  CircuitBits bits;
  bits.reserve(width);
  for (std::uint32_t i = 0; i < width; ++i) {
    const bool set = ((words[i / kWordBits] >> (i % kWordBits)) & 1U) != 0;
    bits.push_back(set ? kTrueLiteral : kFalseLiteral);
  }
  return bits;
}

auto BinaryBits(
    ConstraintCircuit& c, BinaryOperator op, const CircuitBits& a,
    const CircuitBits& b) -> CircuitBits {
  switch (op) {
    case BinaryOperator::kAdd:
      return c.Add(a, b);
    case BinaryOperator::kSubtract:
      return c.Sub(a, b);
    case BinaryOperator::kMultiply:
      return c.Mul(a, b);
    case BinaryOperator::kDivide:
      return c.Div(a, b, false);
    case BinaryOperator::kDivideSigned:
      return c.Div(a, b, true);
    case BinaryOperator::kRemainder:
      return c.Rem(a, b, false);
    case BinaryOperator::kRemainderSigned:
      return c.Rem(a, b, true);
    case BinaryOperator::kAnd:
    case BinaryOperator::kLogicalAnd:
      return c.And(a, b);
    case BinaryOperator::kOr:
    case BinaryOperator::kLogicalOr:
      return c.Or(a, b);
    case BinaryOperator::kXor:
      return c.Xor(a, b);
    case BinaryOperator::kShiftLeft:
      return c.ShiftLeft(a, b);
    case BinaryOperator::kShiftRight:
      return c.ShiftRight(a, b, false);
    case BinaryOperator::kShiftRightSigned:
      return c.ShiftRight(a, b, true);
    case BinaryOperator::kEqual:
      return {c.Equal(a, b)};
    case BinaryOperator::kLess:
      return {c.Less(a, b, false)};
    case BinaryOperator::kLessSigned:
      return {c.Less(a, b, true)};
    case BinaryOperator::kConcatenate: {
      CircuitBits joined = b;
      joined.insert(joined.end(), a.begin(), a.end());
      return joined;
    }
  }
  throw InternalError("BinaryBits: unknown operator");
}

auto UnaryBits(
    ConstraintCircuit& c, UnaryOperator op, const CircuitBits& a,
    std::uint32_t width) -> CircuitBits {
  switch (op) {
    case UnaryOperator::kNegate:
      return c.Neg(a);
    case UnaryOperator::kNot:
      return ConstraintCircuit::Not(a);
    case UnaryOperator::kAnyBit:
      return {c.ReduceOr(a)};
    case UnaryOperator::kSignExtend:
      return ConstraintCircuit::Resize(a, width, true);
  }
  throw InternalError("UnaryBits: unknown operator");
}

}  // namespace

auto BitsOf(const TermList& list, ConstraintCircuit& circuit)
    -> std::vector<CircuitBits> {
  std::vector<CircuitBits> bits;
  bits.reserve(list.terms.size());
  const auto of = [&](TermId id) -> const CircuitBits& { return bits[id.at]; };
  for (const WideTerm& wide : list.terms) {
    const std::uint32_t width = wide.width;
    bits.push_back(
        std::visit(
            Overloaded{
                [&](const ConstantTerm&) {
                  return ConstantBits(*list.ConstantOf(wide), width);
                },
                [&](const LeafTerm&) {
                  CircuitBits inputs;
                  inputs.reserve(width);
                  for (std::uint32_t i = 0; i < width; ++i) {
                    inputs.push_back(circuit.Input());
                  }
                  return inputs;
                },
                [&](const UnaryTerm& term) {
                  return UnaryBits(circuit, term.op, of(term.a), width);
                },
                [&](const BinaryTerm& term) {
                  return BinaryBits(circuit, term.op, of(term.a), of(term.b));
                },
                [&](const SelectTerm& term) {
                  return circuit.Select(
                      of(term.condition).front(), of(term.then_term),
                      of(term.else_term));
                },
                [&](const SliceTerm& term) {
                  const auto first = of(term.of).begin() +
                                     static_cast<std::ptrdiff_t>(term.first);
                  return CircuitBits(
                      first, first + static_cast<std::ptrdiff_t>(width));
                },
                [&](const HoldsPositionTerm& term) {
                  const CircuitBits& size = of(term.size);
                  const std::uint64_t position = term.position;
                  return CircuitBits{circuit.Less(
                      ConstantBits(
                          std::span(&position, 1),
                          static_cast<std::uint32_t>(size.size())),
                      size, false)};
                }},
            wide.term));
  }
  return bits;
}

}  // namespace lyra::runtime

#include "lyra/runtime/constraint_bits.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <span>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/value/integral_words.hpp"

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

// Whether `a` lies in one of the ranges whose least and greatest numbers are
// `bounds` in turn.
auto IsInRanges(
    ConstraintCircuit& c, const CircuitBits& a,
    std::span<const std::uint64_t> bounds) -> CircuitLiteral {
  const auto width = static_cast<std::uint32_t>(a.size());
  CircuitLiteral any = kFalseLiteral;
  for (std::size_t i = 0; i < bounds.size(); i += 2) {
    const CircuitBits low = ConstantBits(bounds.subspan(i, 1), width);
    const CircuitBits high = ConstantBits(bounds.subspan(i + 1, 1), width);
    const CircuitLiteral within = bounds[i] == bounds[i + 1]
                                      ? c.Equal(a, low)
                                      : c.And(
                                            c.Less(a, low, false).Negated(),
                                            c.Less(high, a, false).Negated());
    any = c.Or(any, within);
  }
  return any;
}

}  // namespace

auto LeafBits::Extended(std::uint64_t low, std::uint32_t width) const
    -> std::uint64_t {
  const bool negative =
      sign_extended && chosen != 0 && ((low >> (chosen - 1)) & 1U) != 0;
  return negative ? low | (value::LowBits(width) & ~value::LowBits(chosen))
                  : low;
}

auto FewestBits(const ValueSet& numbers, std::uint32_t width) -> LeafBits {
  const LeafBits as_unsigned{
      .chosen = static_cast<std::uint32_t>(std::bit_width(numbers.Greatest())),
      .sign_extended = false};
  // A number whose highest bit is set is as long, below zero, as what it lacks
  // of all ones.
  const std::uint64_t ones = value::LowBits(width);
  const std::uint64_t positive = ones >> 1U;
  std::uint64_t longest = 0;
  for (const ValueRange& range : numbers.Ranges()) {
    if (range.low <= positive) {
      longest |= std::min(range.high, positive);
    }
    if (range.high > positive) {
      longest |= ones - std::max(range.low, positive + 1);
    }
  }
  const LeafBits as_signed{
      .chosen = static_cast<std::uint32_t>(std::bit_width(longest)) + 1,
      .sign_extended = true};
  return as_signed.chosen < as_unsigned.chosen ? as_signed : as_unsigned;
}

auto BitsOf(
    const TermList& list, ConstraintCircuit& circuit, RandomizeWork& work)
    -> std::vector<CircuitBits> {
  std::vector<LeafBits> leaves;
  for (const WideTerm& wide : list.terms) {
    if (std::holds_alternative<LeafTerm>(wide.term)) {
      leaves.push_back({.chosen = wide.width, .sign_extended = false});
    }
  }
  return BitsOf(list, circuit, leaves, work);
}

auto BitsOf(
    const TermList& list, ConstraintCircuit& circuit,
    std::span<const LeafBits> leaves, RandomizeWork& work)
    -> std::vector<CircuitBits> {
  std::size_t spent = circuit.CostOfMaking();
  const auto spend_made = [&] {
    const std::size_t cost = circuit.CostOfMaking();
    work.Spend(cost - spent);
    spent = cost;
  };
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
                [&](const LeafTerm& term) {
                  const auto [chosen, sign_extended] = leaves[term.leaf.at];
                  CircuitBits inputs;
                  inputs.reserve(width);
                  for (std::uint32_t i = 0; i < chosen; ++i) {
                    inputs.push_back(circuit.Input());
                  }
                  return ConstraintCircuit::Resize(
                      inputs, width, sign_extended);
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
                },
                [&](const AmongTerm& term) {
                  return CircuitBits{IsInRanges(
                      circuit, of(term.of), list.RangeWordsOf(term))};
                },
                [&](const AllDifferentTerm& term) {
                  const std::span<const TermId> operands =
                      list.OperandsOf(term);
                  CircuitLiteral differ = kTrueLiteral;
                  for (std::size_t i = 0; i < operands.size(); ++i) {
                    for (std::size_t j = 0; j < i; ++j) {
                      differ = circuit.And(
                          differ,
                          circuit.Equal(of(operands[i]), of(operands[j]))
                              .Negated());
                    }
                    spend_made();
                  }
                  return CircuitBits{differ};
                }},
            wide.term));
    spend_made();
  }
  return bits;
}

}  // namespace lyra::runtime

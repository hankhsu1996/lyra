#include "lyra/runtime/constraint_circuit.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"

namespace lyra::runtime {

ConstraintCircuit::ConstraintCircuit() {
  nodes_.emplace_back(ConstantNode{});
}

auto ConstraintCircuit::Input() -> CircuitLiteral {
  const auto node = static_cast<std::uint32_t>(nodes_.size());
  nodes_.emplace_back(
      PrimaryInput{.index = static_cast<std::uint32_t>(input_nodes_.size())});
  input_nodes_.push_back(node);
  return CircuitLiteral::Of(node);
}

auto ConstraintCircuit::And(CircuitLiteral a, CircuitLiteral b)
    -> CircuitLiteral {
  if (a == kFalseLiteral || b == kFalseLiteral || a == b.Negated()) {
    return kFalseLiteral;
  }
  if (a == kTrueLiteral || a == b) {
    return b;
  }
  if (b == kTrueLiteral) {
    return a;
  }
  if (b.code < a.code) {
    std::swap(a, b);
  }
  const std::uint64_t key = (std::uint64_t{a.code} << 32U) | b.code;
  const auto [it, inserted] =
      gates_.try_emplace(key, static_cast<std::uint32_t>(nodes_.size()));
  if (inserted) {
    nodes_.emplace_back(AndGate{.left = a, .right = b});
  }
  return CircuitLiteral::Of(it->second);
}

auto ConstraintCircuit::Or(CircuitLiteral a, CircuitLiteral b)
    -> CircuitLiteral {
  return And(a.Negated(), b.Negated()).Negated();
}

auto ConstraintCircuit::Xor(CircuitLiteral a, CircuitLiteral b)
    -> CircuitLiteral {
  // `(p ^ k) ^ k` is `p`, so a sum solved for an operand and added up again is
  // the same gate as the sum.
  for (const auto& [sum, term] : {std::pair{a, b}, std::pair{b, a}}) {
    if (const auto differing = DifferingPairOf(sum.Node())) {
      for (const auto& [one, other] :
           {*differing, std::pair{differing->second, differing->first}}) {
        if (one.Node() == term.Node()) {
          return (one != term) != sum.IsNegated() ? other.Negated() : other;
        }
      }
    }
  }
  // Negating an operand negates what is stated, so one gate serves two bits
  // however each is read.
  const CircuitLiteral p = CircuitLiteral::Of(a.Node());
  const CircuitLiteral q = CircuitLiteral::Of(b.Node());
  const CircuitLiteral differ = Or(And(p, q.Negated()), And(p.Negated(), q));
  return a.IsNegated() != b.IsNegated() ? differ.Negated() : differ;
}

auto ConstraintCircuit::Ite(
    CircuitLiteral condition, CircuitLiteral then_bit, CircuitLiteral else_bit)
    -> CircuitLiteral {
  if (then_bit == else_bit) {
    return then_bit;
  }
  return Or(And(condition, then_bit), And(condition.Negated(), else_bit));
}

auto ConstraintCircuit::Resize(
    const CircuitBits& value, std::size_t width, bool sign_extend)
    -> CircuitBits {
  CircuitBits out(
      value.begin(), value.begin() + static_cast<std::ptrdiff_t>(
                                         std::min(width, value.size())));
  const CircuitLiteral fill =
      sign_extend && !value.empty() ? value.back() : kFalseLiteral;
  out.resize(width, fill);
  return out;
}

auto ConstraintCircuit::Not(const CircuitBits& a) -> CircuitBits {
  CircuitBits out;
  out.reserve(a.size());
  for (const CircuitLiteral bit : a) {
    out.push_back(bit.Negated());
  }
  return out;
}

auto ConstraintCircuit::And(const CircuitBits& a, const CircuitBits& b)
    -> CircuitBits {
  CircuitBits out(a.size());
  for (std::size_t i = 0; i < a.size(); ++i) {
    out[i] = And(a[i], b[i]);
  }
  return out;
}

auto ConstraintCircuit::Or(const CircuitBits& a, const CircuitBits& b)
    -> CircuitBits {
  CircuitBits out(a.size());
  for (std::size_t i = 0; i < a.size(); ++i) {
    out[i] = Or(a[i], b[i]);
  }
  return out;
}

auto ConstraintCircuit::Xor(const CircuitBits& a, const CircuitBits& b)
    -> CircuitBits {
  CircuitBits out(a.size());
  for (std::size_t i = 0; i < a.size(); ++i) {
    out[i] = Xor(a[i], b[i]);
  }
  return out;
}

namespace {

// How many of the low bits of `a` write the number it is in two's complement,
// the rest being the last of them again. Arithmetic is stated over these alone,
// since the rest of an answer follows from the bits an operation can carry
// into (as LLVM narrows a division to the width its operands need), so what it
// costs is what the numbers can be and not the type they were declared in.
auto SignificantBits(const CircuitBits& a) -> std::size_t {
  std::size_t bits = a.size();
  while (bits > 1 && a[bits - 2] == a.back()) {
    --bits;
  }
  return bits;
}

auto SignificantBits(const CircuitBits& a, const CircuitBits& b)
    -> std::size_t {
  return std::max(SignificantBits(a), SignificantBits(b));
}

}  // namespace

auto ConstraintCircuit::Add(const CircuitBits& a, const CircuitBits& b)
    -> CircuitBits {
  CircuitBits out(std::min(a.size(), SignificantBits(a, b) + 1));
  CircuitLiteral carry = kFalseLiteral;
  for (std::size_t i = 0; i < out.size(); ++i) {
    const CircuitLiteral half = Xor(a[i], b[i]);
    out[i] = Xor(half, carry);
    carry = Or(And(a[i], b[i]), And(half, carry));
  }
  return Resize(out, a.size(), true);
}

auto ConstraintCircuit::Neg(const CircuitBits& a) -> CircuitBits {
  CircuitBits one(a.size(), kFalseLiteral);
  if (!one.empty()) {
    one[0] = kTrueLiteral;
  }
  return Add(Not(a), one);
}

auto ConstraintCircuit::Sub(const CircuitBits& a, const CircuitBits& b)
    -> CircuitBits {
  // a + ~b + 1, the carry into the lowest bit standing for the one.
  CircuitBits out(std::min(a.size(), SignificantBits(a, b) + 1));
  CircuitLiteral carry = kTrueLiteral;
  for (std::size_t i = 0; i < out.size(); ++i) {
    const CircuitLiteral nb = b[i].Negated();
    const CircuitLiteral half = Xor(a[i], nb);
    out[i] = Xor(half, carry);
    carry = Or(And(a[i], nb), And(half, carry));
  }
  return Resize(out, a.size(), true);
}

auto ConstraintCircuit::Mul(const CircuitBits& a, const CircuitBits& b)
    -> CircuitBits {
  const std::size_t width =
      std::min(a.size(), SignificantBits(a) + SignificantBits(b));
  CircuitBits product(width, kFalseLiteral);
  for (std::size_t i = 0; i < width; ++i) {
    CircuitBits partial(width, kFalseLiteral);
    for (std::size_t j = 0; i + j < width; ++j) {
      partial[i + j] = And(a[j], b[i]);
    }
    product = Add(product, partial);
  }
  return Resize(product, a.size(), true);
}

namespace {

struct DivRem {
  CircuitBits quotient;
  CircuitBits remainder;
};

// Restoring division, one quotient bit per dividend bit from the top: the
// partial remainder takes the next dividend bit, and the divisor is taken
// away wherever it fits.
auto UnsignedDivRem(
    ConstraintCircuit& c, const CircuitBits& a, const CircuitBits& b)
    -> DivRem {
  const std::size_t width = a.size();
  const CircuitBits divisor = ConstraintCircuit::Resize(b, width + 1, false);
  CircuitBits remainder(width + 1, kFalseLiteral);
  CircuitBits quotient(width, kFalseLiteral);
  for (std::size_t step = width; step-- > 0;) {
    CircuitBits shifted(width + 1);
    shifted[0] = a[step];
    for (std::size_t i = 1; i <= width; ++i) {
      shifted[i] = remainder[i - 1];
    }
    const CircuitLiteral fits = c.Less(shifted, divisor, false).Negated();
    quotient[step] = fits;
    remainder = c.Select(fits, c.Sub(shifted, divisor), shifted);
  }
  return {
      .quotient = std::move(quotient),
      .remainder = ConstraintCircuit::Resize(remainder, width, false)};
}

auto DivideAndRemainder(
    ConstraintCircuit& c, const CircuitBits& dividend,
    const CircuitBits& divisor, bool is_signed) -> DivRem {
  const std::size_t width = dividend.size();
  if (width == 0) {
    return {};
  }
  // A signed quotient takes one bit more than its operands where the least
  // number is divided by minus one. Read as unsigned, a number that may be
  // below zero is as large as its type lets it be.
  std::size_t bits = width;
  if (is_signed) {
    bits = std::min(width, SignificantBits(dividend, divisor) + 1);
  } else if (
      dividend.back() == kFalseLiteral && divisor.back() == kFalseLiteral) {
    bits = SignificantBits(dividend, divisor);
  }
  const CircuitBits a = ConstraintCircuit::Resize(dividend, bits, false);
  const CircuitBits b = ConstraintCircuit::Resize(divisor, bits, false);
  const auto whole = [&](const CircuitBits& answer) {
    return ConstraintCircuit::Resize(answer, width, is_signed);
  };
  const CircuitBits zero(bits, kFalseLiteral);
  const CircuitLiteral by_zero = c.Equal(b, zero);
  if (!is_signed) {
    DivRem result = UnsignedDivRem(c, a, b);
    return {
        .quotient = whole(c.Select(by_zero, zero, result.quotient)),
        .remainder = whole(c.Select(by_zero, zero, result.remainder))};
  }
  const CircuitLiteral a_negative = a.back();
  const CircuitLiteral b_negative = b.back();
  const CircuitBits a_magnitude = c.Select(a_negative, c.Neg(a), a);
  const CircuitBits b_magnitude = c.Select(b_negative, c.Neg(b), b);
  const DivRem magnitude = UnsignedDivRem(c, a_magnitude, b_magnitude);
  // LRM 11.4.3: a quotient truncates toward zero, and a remainder takes the
  // sign of the first operand.
  const CircuitBits quotient = c.Select(
      c.Xor(a_negative, b_negative), c.Neg(magnitude.quotient),
      magnitude.quotient);
  const CircuitBits remainder =
      c.Select(a_negative, c.Neg(magnitude.remainder), magnitude.remainder);
  return {
      .quotient = whole(c.Select(by_zero, zero, quotient)),
      .remainder = whole(c.Select(by_zero, zero, remainder))};
}

}  // namespace

auto ConstraintCircuit::Div(
    const CircuitBits& a, const CircuitBits& b, bool is_signed) -> CircuitBits {
  return DivideAndRemainder(*this, a, b, is_signed).quotient;
}

auto ConstraintCircuit::Rem(
    const CircuitBits& a, const CircuitBits& b, bool is_signed) -> CircuitBits {
  return DivideAndRemainder(*this, a, b, is_signed).remainder;
}

namespace {

// Shifts `a` by the amount `amount` states, one stage per bit of the amount:
// a stage whose distance reaches past the value moves everything out.
auto Shift(
    ConstraintCircuit& c, const CircuitBits& a, const CircuitBits& amount,
    bool left, CircuitLiteral fill) -> CircuitBits {
  const std::size_t width = a.size();
  CircuitBits value = a;
  CircuitLiteral beyond = kFalseLiteral;
  for (std::size_t k = 0; k < amount.size(); ++k) {
    if (k >= 63 || (std::size_t{1} << k) >= width) {
      beyond = c.Or(beyond, amount[k]);
      continue;
    }
    const std::size_t distance = std::size_t{1} << k;
    CircuitBits moved(width, fill);
    for (std::size_t i = 0; i < width; ++i) {
      if (left && i >= distance) {
        moved[i] = value[i - distance];
      } else if (!left && i + distance < width) {
        moved[i] = value[i + distance];
      }
    }
    value = c.Select(amount[k], moved, value);
  }
  return c.Select(beyond, CircuitBits(width, fill), value);
}

}  // namespace

auto ConstraintCircuit::ShiftLeft(
    const CircuitBits& a, const CircuitBits& amount) -> CircuitBits {
  return Shift(*this, a, amount, true, kFalseLiteral);
}

auto ConstraintCircuit::ShiftRight(
    const CircuitBits& a, const CircuitBits& amount, bool arithmetic)
    -> CircuitBits {
  const CircuitLiteral fill =
      arithmetic && !a.empty() ? a.back() : kFalseLiteral;
  return Shift(*this, a, amount, false, fill);
}

auto ConstraintCircuit::Equal(const CircuitBits& a, const CircuitBits& b)
    -> CircuitLiteral {
  CircuitLiteral equal = kTrueLiteral;
  const std::size_t bits = SignificantBits(a, b);
  for (std::size_t i = 0; i < bits; ++i) {
    equal = And(equal, Xor(a[i], b[i]).Negated());
  }
  return equal;
}

auto ConstraintCircuit::Less(
    const CircuitBits& a, const CircuitBits& b, bool is_signed)
    -> CircuitLiteral {
  // From the lowest bit up: below the bits read so far a is less where this
  // bit decides it, or where the bits agree and the lower ones did. A signed
  // comparison is the unsigned one with the sign bits read the other way. Two
  // numbers cut to the bits that write both keep their order either way.
  CircuitLiteral less = kFalseLiteral;
  const std::size_t bits = SignificantBits(a, b);
  for (std::size_t i = 0; i < bits; ++i) {
    const bool flip = is_signed && i + 1 == bits;
    const CircuitLiteral ai = flip ? a[i].Negated() : a[i];
    const CircuitLiteral bi = flip ? b[i].Negated() : b[i];
    less = Or(And(ai.Negated(), bi), And(Xor(ai, bi).Negated(), less));
  }
  return less;
}

auto ConstraintCircuit::ReduceOr(const CircuitBits& a) -> CircuitLiteral {
  CircuitLiteral out = kFalseLiteral;
  for (const CircuitLiteral bit : a) {
    out = Or(out, bit);
  }
  return out;
}

auto ConstraintCircuit::Select(
    CircuitLiteral condition, const CircuitBits& then_bits,
    const CircuitBits& else_bits) -> CircuitBits {
  CircuitBits out(then_bits.size());
  for (std::size_t i = 0; i < then_bits.size(); ++i) {
    out[i] = Ite(condition, then_bits[i], else_bits[i]);
  }
  return out;
}

auto ConstraintCircuit::IsInput(std::uint32_t node) const -> bool {
  return std::holds_alternative<PrimaryInput>(nodes_[node]);
}

auto ConstraintCircuit::InputIndex(std::uint32_t node) const -> std::uint32_t {
  const auto* input = std::get_if<PrimaryInput>(&nodes_[node]);
  if (input == nullptr) {
    throw InternalError(
        "ConstraintCircuit: only an input has an input position");
  }
  return input->index;
}

auto ConstraintCircuit::InputNode(std::uint32_t index) const -> std::uint32_t {
  return input_nodes_[index];
}

auto ConstraintCircuit::InputCount() const -> std::uint32_t {
  return static_cast<std::uint32_t>(input_nodes_.size());
}

auto ConstraintCircuit::NodeCount() const -> std::uint32_t {
  return static_cast<std::uint32_t>(nodes_.size());
}

auto ConstraintCircuit::FaninOf(std::uint32_t node) const
    -> std::pair<CircuitLiteral, CircuitLiteral> {
  const auto* gate = std::get_if<AndGate>(&nodes_[node]);
  if (gate == nullptr) {
    throw InternalError("ConstraintCircuit: only a gate has fanins");
  }
  return {gate->left, gate->right};
}

auto ConstraintCircuit::DifferingPairOf(std::uint32_t node) const
    -> std::optional<std::pair<CircuitLiteral, CircuitLiteral>> {
  const auto* gate = std::get_if<AndGate>(&nodes_[node]);
  if (gate == nullptr || !gate->left.IsNegated() || !gate->right.IsNegated()) {
    return std::nullopt;
  }
  const auto* not_both = std::get_if<AndGate>(&nodes_[gate->left.Node()]);
  const auto* not_neither = std::get_if<AndGate>(&nodes_[gate->right.Node()]);
  if (not_both == nullptr || not_neither == nullptr) {
    return std::nullopt;
  }
  const CircuitLiteral a = not_both->left;
  const CircuitLiteral b = not_both->right;
  const CircuitLiteral c = not_neither->left;
  const CircuitLiteral d = not_neither->right;
  if ((c == a.Negated() && d == b.Negated()) ||
      (c == b.Negated() && d == a.Negated())) {
    return std::pair{a, b};
  }
  return std::nullopt;
}

auto ConstraintCircuit::Depths() const -> std::vector<std::uint32_t> {
  std::vector<std::uint32_t> depths;
  depths.reserve(nodes_.size());
  // A gate is made after the nodes it reads.
  for (const auto& node : nodes_) {
    const auto* gate = std::get_if<AndGate>(&node);
    depths.push_back(
        gate == nullptr
            ? 0
            : 1 + std::max(
                      depths[gate->left.Node()], depths[gate->right.Node()]));
  }
  return depths;
}

auto ConstraintCircuit::ConjunctsOf(CircuitLiteral condition) const
    -> std::vector<CircuitLiteral> {
  std::vector<CircuitLiteral> conjuncts;
  std::vector<bool> met(2 * nodes_.size(), false);
  std::vector<CircuitLiteral> walk{condition};
  while (!walk.empty()) {
    const CircuitLiteral literal = walk.back();
    walk.pop_back();
    if (met[literal.code]) {
      continue;
    }
    if (met[literal.Negated().code]) {
      return {kFalseLiteral};
    }
    met[literal.code] = true;
    const std::uint32_t node = literal.Node();
    const auto* gate = std::get_if<AndGate>(&nodes_[node]);
    if (literal.IsNegated() || gate == nullptr ||
        DifferingPairOf(node).has_value()) {
      conjuncts.push_back(literal);
      continue;
    }
    walk.push_back(gate->right);
    walk.push_back(gate->left);
  }
  return conjuncts;
}

auto ConstraintCircuit::HeldBytes() const -> std::size_t {
  // A gate looked up is its key, its node and the links of its table.
  constexpr std::size_t kGateBytes =
      sizeof(decltype(gates_)::value_type) + (3 * sizeof(void*));
  return (nodes_.size() * sizeof(Node)) +
         (input_nodes_.size() * sizeof(std::uint32_t)) +
         (gates_.size() * kGateBytes);
}

CircuitFunction::CircuitFunction(
    const ConstraintCircuit& circuit, const CircuitBits& bits) {
  std::uint32_t last = 0;
  for (const CircuitLiteral bit : bits) {
    last = std::max(last, bit.Node());
  }
  std::vector<bool> met(last + 1, false);
  std::vector<std::uint32_t> placed{0};
  std::vector<std::uint32_t> gates;
  std::vector<std::uint32_t> walk;
  met[0] = true;
  const auto meet = [&](std::uint32_t node) {
    if (met[node]) {
      return;
    }
    met[node] = true;
    if (circuit.IsInput(node)) {
      placed.push_back(node);
      inputs_.push_back(circuit.InputIndex(node));
    } else {
      gates.push_back(node);
      walk.push_back(node);
    }
  };
  for (const CircuitLiteral bit : bits) {
    meet(bit.Node());
  }
  while (!walk.empty()) {
    const auto [left, right] = circuit.FaninOf(walk.back());
    walk.pop_back();
    meet(left.Node());
    meet(right.Node());
  }
  // A gate is made after the nodes it reads, so in the order made each finds
  // them settled.
  std::ranges::sort(gates);
  placed.insert(placed.end(), gates.begin(), gates.end());
  std::vector<std::uint32_t> place_of(last + 1, 0);
  std::uint32_t place = 0;
  for (const std::uint32_t node : placed) {
    place_of[node] = place++;
  }
  const auto placed_as = [&](CircuitLiteral literal) {
    const CircuitLiteral at = CircuitLiteral::Of(place_of[literal.Node()]);
    return literal.IsNegated() ? at.Negated() : at;
  };
  gates_.reserve(gates.size());
  for (const std::uint32_t gate : gates) {
    const auto [left, right] = circuit.FaninOf(gate);
    gates_.emplace_back(placed_as(left), placed_as(right));
  }
  bits_.reserve(bits.size());
  for (const CircuitLiteral bit : bits) {
    bits_.push_back(placed_as(bit));
  }
}

auto CircuitFunction::At(const std::vector<bool>& inputs) const
    -> std::vector<bool> {
  // A byte to a bit, which a gate reads and writes without masking.
  std::vector<std::uint8_t> value;
  value.reserve(1 + inputs_.size() + gates_.size());
  value.push_back(0);
  for (const std::uint32_t input : inputs_) {
    value.push_back(inputs[input] ? 1 : 0);
  }
  const auto read = [&](CircuitLiteral literal) -> std::uint8_t {
    return static_cast<std::uint8_t>(
        value[literal.Node()] ^ (literal.code & 1U));
  };
  for (const auto& [left, right] : gates_) {
    value.push_back(static_cast<std::uint8_t>(read(left) & read(right)));
  }
  std::vector<bool> out;
  out.reserve(bits_.size());
  for (const CircuitLiteral bit : bits_) {
    out.push_back(read(bit) != 0);
  }
  return out;
}

auto CircuitFunction::HeldBytes() const -> std::size_t {
  return (inputs_.size() * sizeof(std::uint32_t)) +
         (gates_.size() * sizeof(gates_.front())) +
         (bits_.size() * sizeof(CircuitLiteral));
}

}  // namespace lyra::runtime

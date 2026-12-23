#include "lyra/runtime/independent_draw.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <queue>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"

namespace lyra::runtime {

namespace {

// `literal` where the node it reads is `value`.
auto Substitute(CircuitLiteral literal, CircuitLiteral value)
    -> CircuitLiteral {
  return literal.IsNegated() ? value.Negated() : value;
}

// Three literals of which an even number are true, so that any two give the
// third.
using EvenOfThree = std::array<CircuitLiteral, 3>;

// What relates the nodes of a circuit to each other, by node.
struct Relations {
  // The gates reading each node.
  std::vector<std::vector<std::uint32_t>> readers;
  std::vector<EvenOfThree> even;
  // The entries of `even` each node is in.
  std::vector<std::vector<std::uint32_t>> even_of;
};

auto RelationsOf(const ConstraintCircuit& circuit) -> Relations {
  Relations relations;
  relations.readers.resize(circuit.NodeCount());
  relations.even_of.resize(circuit.NodeCount());
  for (std::uint32_t node = 1; node < circuit.NodeCount(); ++node) {
    if (circuit.IsInput(node)) {
      continue;
    }
    const auto [left, right] = circuit.FaninOf(node);
    relations.readers[left.Node()].push_back(node);
    relations.readers[right.Node()].push_back(node);
    if (const auto differing = circuit.DifferingPairOf(node)) {
      const EvenOfThree even{
          CircuitLiteral::Of(node), differing->first, differing->second};
      for (const CircuitLiteral literal : even) {
        relations.even_of[literal.Node()].push_back(
            static_cast<std::uint32_t>(relations.even.size()));
      }
      relations.even.push_back(even);
    }
  }
  return relations;
}

// What holds of the nodes of a circuit wherever a condition does, as far as one
// gate at a time tells: which are constant and which equal another. The smaller
// of two classes of equal nodes joins the larger, so a node changes class at
// most as often as the logarithm of how many there are, and each change looks
// again only at the gates beside the node.
class Consequences {
 public:
  Consequences(
      const ConstraintCircuit& circuit, const Relations& relations,
      CircuitLiteral condition) {
    class_of_.reserve(circuit.NodeCount());
    members_.reserve(circuit.NodeCount());
    for (std::uint32_t node = 0; node < circuit.NodeCount(); ++node) {
      class_of_.push_back(CircuitLiteral::Of(node));
      members_.push_back({node});
    }
    Equate(condition, kTrueLiteral);
    while (!changed_.empty() && !contradictory_) {
      const std::uint32_t node = changed_.back();
      changed_.pop_back();
      if (node != 0 && !circuit.IsInput(node)) {
        ReadGate(circuit, node);
      }
      for (const std::uint32_t gate : relations.readers[node]) {
        ReadGate(circuit, gate);
      }
      for (const std::uint32_t even : relations.even_of[node]) {
        ReadEven(relations.even[even]);
      }
    }
  }

  // Whether this shows that nothing makes the condition true.
  [[nodiscard]] auto Contradictory() const -> bool {
    return contradictory_;
  }
  // The literal standing for every one equal to `literal`, a constant where it
  // is one.
  [[nodiscard]] auto ClassOf(CircuitLiteral literal) const -> CircuitLiteral {
    return Substitute(literal, class_of_[literal.Node()]);
  }
  // The nodes of the class `node` stands for, each equal to it or to its
  // negation.
  [[nodiscard]] auto MembersOf(std::uint32_t node) const
      -> std::span<const std::uint32_t> {
    return members_[node];
  }

 private:
  void Equate(CircuitLiteral a, CircuitLiteral b) {
    CircuitLiteral kept = ClassOf(a);
    CircuitLiteral joined = ClassOf(b);
    if (kept.Node() == joined.Node()) {
      contradictory_ = contradictory_ || kept != joined;
      return;
    }
    if (joined.IsConstant() ||
        (!kept.IsConstant() &&
         members_[kept.Node()].size() < members_[joined.Node()].size())) {
      std::swap(kept, joined);
    }
    // What the node standing for the joined class equals.
    const CircuitLiteral value = Substitute(joined, kept);
    for (const std::uint32_t node : members_[joined.Node()]) {
      class_of_[node] = Substitute(class_of_[node], value);
      members_[kept.Node()].push_back(node);
      changed_.push_back(node);
    }
    members_[joined.Node()] = {};
  }

  void ReadGate(const ConstraintCircuit& circuit, std::uint32_t gate) {
    const auto [left, right] = circuit.FaninOf(gate);
    const CircuitLiteral l = ClassOf(left);
    const CircuitLiteral r = ClassOf(right);
    const CircuitLiteral own = CircuitLiteral::Of(gate);
    if (l == kFalseLiteral || r == kFalseLiteral || l == r.Negated()) {
      Equate(own, kFalseLiteral);
    } else if (l == kTrueLiteral || l == r) {
      Equate(own, r);
    } else if (r == kTrueLiteral) {
      Equate(own, l);
    }
    if (ClassOf(own) == kTrueLiteral) {
      Equate(left, kTrueLiteral);
      Equate(right, kTrueLiteral);
    }
  }

  void ReadEven(const EvenOfThree& even) {
    for (std::size_t i = 0; i < even.size(); ++i) {
      const CircuitLiteral own = ClassOf(even.at(i));
      if (own.IsConstant()) {
        const CircuitLiteral other = even.at((i + 1) % even.size());
        const CircuitLiteral another = even.at((i + 2) % even.size());
        Equate(other, own == kTrueLiteral ? another.Negated() : another);
      }
    }
  }

  // The literal standing for the class of each node, as the node reads it.
  std::vector<CircuitLiteral> class_of_;
  std::vector<std::vector<std::uint32_t>> members_;
  // The nodes whose class changed since what is beside them was last read.
  std::vector<std::uint32_t> changed_;
  bool contradictory_ = false;
};

// Works out the inputs of a condition from those chosen freely, each as soon as
// what is known gives it. What gives a node is known before it is, so nothing
// is ever worked out from itself, and every relation a node is in is tried
// until one gives it. A relation is tried once for each of its nodes that
// becomes known, so the work follows the size of the circuit.
class Derivation {
 public:
  Derivation(
      const ConstraintCircuit& from, const Relations& relations,
      const Consequences& consequences, ConstraintCircuit& to)
      : from_(&from),
        relations_(&relations),
        consequences_(&consequences),
        to_(&to),
        depth_(from.Depths()),
        is_computed_(from.NodeCount(), false),
        known_(from.NodeCount()) {
    for (std::uint32_t node = 1; node < from.NodeCount(); ++node) {
      if (!from.IsInput(node)) {
        is_computed_[consequences.ClassOf(CircuitLiteral::Of(node)).Node()] =
            true;
      }
    }
    Learn(kFalseLiteral, kFalseLiteral);
    Propagate();
  }

  // Makes every input among `nodes` known, choosing freely those nothing known
  // gives.
  void Settle(std::vector<std::uint32_t> nodes) {
    // One chosen before what it depends on leaves that with a choice it does
    // not have, so the ones that depend on least are chosen first.
    std::vector<std::pair<Dependence, std::uint32_t>> by_dependence;
    by_dependence.reserve(nodes.size());
    for (const std::uint32_t node : nodes) {
      by_dependence.emplace_back(DependenceOf(node), node);
    }
    std::ranges::stable_sort(
        by_dependence, {}, &std::pair<Dependence, std::uint32_t>::first);
    for (const auto& [dependence, node] : by_dependence) {
      if (!ValueOf(CircuitLiteral::Of(node)).has_value()) {
        Learn(CircuitLiteral::Of(node), to_->Input());
        chosen_.push_back(from_->InputIndex(node));
        Propagate();
      }
    }
  }

  // The inputs chosen freely, each the input of the result at its place.
  [[nodiscard]] auto Chosen() const -> const std::vector<std::uint32_t>& {
    return chosen_;
  }

  // What `literal` is worked out as, or none where it is not known yet.
  [[nodiscard]] auto ValueOf(CircuitLiteral literal) const
      -> std::optional<CircuitLiteral> {
    const CircuitLiteral of = consequences_->ClassOf(literal);
    const std::optional<CircuitLiteral>& value = known_[of.Node()];
    if (!value.has_value()) {
      return std::nullopt;
    }
    return Substitute(of, *value);
  }

 private:
  // What an input could be worked out from.
  struct Dependence {
    // Whether it equals what the condition computes, a sum or a product say,
    // which is given by its operands rather than the other way round.
    bool computed = false;
    // How deep the shallowest relation that could be solved for it lies, as the
    // carries make each bit of a sum's operand depend on every bit below it.
    std::uint32_t depth = 0;

    auto operator<=>(const Dependence&) const = default;
  };

  [[nodiscard]] auto DependenceOf(std::uint32_t input) const -> Dependence {
    Dependence out{
        .computed =
            is_computed_[consequences_->ClassOf(CircuitLiteral::Of(input))
                             .Node()]};
    for (const std::uint32_t of : relations_->even_of[input]) {
      const auto& [a, b, c] = relations_->even[of];
      const std::uint32_t solved =
          std::max({depth_[a.Node()], depth_[b.Node()], depth_[c.Node()]});
      out.depth = out.depth == 0 ? solved : std::min(out.depth, solved);
    }
    return out;
  }

  void Learn(CircuitLiteral literal, CircuitLiteral value) {
    const CircuitLiteral of = consequences_->ClassOf(literal);
    known_[of.Node()] = Substitute(of, value);
    unread_.push(of.Node());
  }

  void Propagate() {
    while (!unread_.empty()) {
      const std::uint32_t known = unread_.front();
      unread_.pop();
      for (const std::uint32_t node : consequences_->MembersOf(known)) {
        for (const std::uint32_t gate : relations_->readers[node]) {
          // One stating that two bits differ is solved from the two, so that
          // it is built as the condition is and the same gate stands for both.
          if (from_->DifferingPairOf(gate).has_value()) {
            continue;
          }
          const auto [left, right] = from_->FaninOf(gate);
          const auto l = ValueOf(left);
          const auto r = ValueOf(right);
          if (l.has_value() && r.has_value() &&
              !ValueOf(CircuitLiteral::Of(gate)).has_value()) {
            Learn(CircuitLiteral::Of(gate), to_->And(*l, *r));
          }
        }
        for (const std::uint32_t even : relations_->even_of[node]) {
          Solve(relations_->even[even]);
        }
      }
    }
  }

  void Solve(const EvenOfThree& even) {
    for (std::size_t i = 0; i < even.size(); ++i) {
      const auto a = ValueOf(even.at((i + 1) % even.size()));
      const auto b = ValueOf(even.at((i + 2) % even.size()));
      if (a.has_value() && b.has_value() && !ValueOf(even.at(i)).has_value()) {
        Learn(even.at(i), to_->Xor(*a, *b));
      }
    }
  }

  const ConstraintCircuit* from_;
  const Relations* relations_;
  const Consequences* consequences_;
  ConstraintCircuit* to_;
  std::vector<std::uint32_t> depth_;
  // Whether a gate is in the class each node stands for.
  std::vector<bool> is_computed_;
  // What the node standing for each class is worked out as.
  std::vector<std::optional<CircuitLiteral>> known_;
  // The known classes whose relations are still to be tried.
  std::queue<std::uint32_t> unread_;
  std::vector<std::uint32_t> chosen_;
};

// Builds in one circuit what literals of another read, given the other's inputs
// in the same positions.
class ConeCopier {
 public:
  ConeCopier(const ConstraintCircuit& from, ConstraintCircuit& to)
      : from_(&from), to_(&to), copied_(from.NodeCount()) {
    copied_[0] = kFalseLiteral;
    for (std::uint32_t input = 0; input < from.InputCount(); ++input) {
      copied_[from.InputNode(input)] = CircuitLiteral::Of(to.InputNode(input));
    }
  }

  auto Of(CircuitLiteral literal) -> CircuitLiteral {
    std::vector<std::uint32_t> walk{literal.Node()};
    while (!walk.empty()) {
      const std::uint32_t node = walk.back();
      if (copied_[node].has_value()) {
        walk.pop_back();
        continue;
      }
      const auto [left, right] = from_->FaninOf(node);
      const std::optional<CircuitLiteral> l = copied_[left.Node()];
      const std::optional<CircuitLiteral> r = copied_[right.Node()];
      if (l.has_value() && r.has_value()) {
        copied_[node] = to_->And(Substitute(left, *l), Substitute(right, *r));
        walk.pop_back();
        continue;
      }
      walk.push_back(r.has_value() ? left.Node() : right.Node());
    }
    return Substitute(literal, *copied_[literal.Node()]);
  }

 private:
  const ConstraintCircuit* from_;
  ConstraintCircuit* to_;
  std::vector<std::optional<CircuitLiteral>> copied_;
};

}  // namespace

auto IndependentDrawOf(
    const ConstraintCircuit& circuit, CircuitLiteral condition,
    std::span<const std::uint32_t> inputs, std::span<const std::uint32_t> order)
    -> IndependentDraw {
  IndependentDraw draw;
  const Relations relations = RelationsOf(circuit);
  const Consequences consequences(circuit, relations, condition);
  if (consequences.Contradictory()) {
    draw.condition = kFalseLiteral;
    draw.asked.assign(inputs.size(), kFalseLiteral);
    return draw;
  }
  std::vector<bool> is_drawn(circuit.InputCount(), false);
  std::vector<std::uint32_t> drawn;
  drawn.reserve(inputs.size());
  for (const std::uint32_t input : inputs) {
    is_drawn[input] = true;
    drawn.push_back(circuit.InputNode(input));
  }
  std::vector<std::uint32_t> others;
  for (std::uint32_t input = 0; input < circuit.InputCount(); ++input) {
    if (!is_drawn[input]) {
      others.push_back(circuit.InputNode(input));
    }
  }
  // The drawn inputs are settled before any other is known, so none is worked
  // out from one the draw does not decide.
  ConstraintCircuit derived;
  Derivation derivation(circuit, relations, consequences, derived);
  derivation.Settle(std::move(drawn));
  const std::uint32_t left_to_draw = derived.InputCount();
  derivation.Settle(std::move(others));
  // The condition is read from its own gates, never from what follows from it,
  // so whatever it still asks of the inputs chosen stays in it.
  std::vector<CircuitLiteral> value(circuit.NodeCount(), kFalseLiteral);
  const auto read = [&](CircuitLiteral literal) {
    return Substitute(literal, value[literal.Node()]);
  };
  for (std::uint32_t node = 1; node < circuit.NodeCount(); ++node) {
    if (circuit.IsInput(node)) {
      value[node] = *derivation.ValueOf(CircuitLiteral::Of(node));
    } else if (const auto differing = circuit.DifferingPairOf(node)) {
      value[node] =
          derived.Xor(read(differing->first), read(differing->second));
    } else {
      const auto [left, right] = circuit.FaninOf(node);
      value[node] = derived.And(read(left), read(right));
    }
  }
  for (std::uint32_t input = 0; input < derived.InputCount(); ++input) {
    const CircuitLiteral made = draw.circuit.Input();
    if (input < left_to_draw) {
      draw.inputs.push_back(draw.circuit.InputIndex(made.Node()));
    }
  }
  std::vector<std::optional<std::uint32_t>> left_as(circuit.InputCount());
  for (std::uint32_t input = 0; input < derived.InputCount(); ++input) {
    left_as[derivation.Chosen()[input]] = input;
  }
  for (const std::uint32_t input : order) {
    if (left_as[input].has_value()) {
      draw.order.push_back(*left_as[input]);
    }
  }
  ConeCopier copy(derived, draw.circuit);
  draw.asked.reserve(inputs.size());
  for (const std::uint32_t input : inputs) {
    draw.asked.push_back(
        copy.Of(read(CircuitLiteral::Of(circuit.InputNode(input)))));
  }
  draw.condition = copy.Of(read(condition));
  return draw;
}

}  // namespace lyra::runtime

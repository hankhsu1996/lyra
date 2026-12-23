#include "lyra/runtime/constraint_sat.hpp"

#include <algorithm>
#include <cadical.hpp>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <memory>
#include <optional>
#include <span>
#include <unordered_set>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/run_work.hpp"

namespace lyra::runtime {

namespace {

// CaDiCaL's answers to `solve`.
constexpr int kSatisfiable = 10;
constexpr int kUnsatisfiable = 20;

// Whether some assignment makes what the solver holds true.
auto Solvable(CaDiCaL::Solver& solver) -> bool {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().Randomizing().sat_questions;
  }
  switch (solver.solve()) {
    case kSatisfiable:
      return true;
    case kUnsatisfiable:
      return false;
    default:
      throw InternalError(
          "ConstraintSat: the solver stopped without an answer -- please "
          "report this as a bug");
  }
}

}  // namespace

ConstraintSat::ConstraintSat(const ConstraintCircuit& circuit)
    : circuit_(&circuit) {
}

ConstraintSat::~ConstraintSat() = default;

void ConstraintSat::Require(CircuitLiteral condition) {
  unloaded_.push_back(condition);
}

auto ConstraintSat::LoadedSolver() -> CaDiCaL::Solver& {
  if (solver_ == nullptr) {
    if constexpr (kKeepsStatistics) {
      ++TheKeptWork().Randomizing().sat_solvers_built;
    }
    solver_ = std::make_unique<CaDiCaL::Solver>();
    // Simplifying a formula before searching it pays where the search is long.
    // The questions asked here are many and each is short, so it costs far
    // more than it saves.
    solver_->set("preprocesslight", 0);
    const int constant = solver_->declare_one_more_variable();
    solver_->add(-constant);
    solver_->add(0);
    variable_of_.emplace(kFalseLiteral.Node(), constant);
    kept_.resize(static_cast<std::size_t>(constant) + 1);
  }
  for (const CircuitLiteral condition : unloaded_) {
    const int literal = Encode(condition);
    solver_->add(literal);
    solver_->add(0);
    kept_valid_ &= KeptHolding(literal);
  }
  unloaded_.clear();
  return *solver_;
}

auto ConstraintSat::Encode(CircuitLiteral literal) -> int {
  const auto literal_of = [&](CircuitLiteral l) {
    const int variable = variable_of_.at(l.Node());
    return l.IsNegated() ? -variable : variable;
  };
  std::unordered_set<std::uint32_t> seen;
  std::vector<std::uint32_t> cone;
  std::vector<std::uint32_t> stack{literal.Node()};
  while (!stack.empty()) {
    const std::uint32_t node = stack.back();
    stack.pop_back();
    if (variable_of_.contains(node) || !seen.insert(node).second) {
      continue;
    }
    cone.push_back(node);
    if (!circuit_->IsInput(node)) {
      const auto [left, right] = circuit_->FaninOf(node);
      stack.push_back(left.Node());
      stack.push_back(right.Node());
    }
  }
  // A gate is made after its inputs, so the order made puts each after them.
  std::ranges::sort(cone);
  // One variable per gate and input, each gate tied to its inputs by three
  // clauses (Tseitin's encoding). The assignments kept are carried on to each,
  // a gate holding what its inputs give it, so those that make everything told
  // true still do.
  for (const std::uint32_t node : cone) {
    const int variable = solver_->declare_one_more_variable();
    variable_of_.emplace(node, variable);
    std::uint64_t held = 0;
    if (!circuit_->IsInput(node)) {
      const auto [left, right] = circuit_->FaninOf(node);
      const int left_literal = literal_of(left);
      const int right_literal = literal_of(right);
      for (const int clause :
           {-variable, left_literal, 0, -variable, right_literal, 0, variable,
            -left_literal, -right_literal, 0}) {
        solver_->add(clause);
      }
      held = KeptHolding(left_literal) & KeptHolding(right_literal);
    }
    kept_.resize(static_cast<std::size_t>(variable) + 1);
    kept_.back() = held;
  }
  return literal_of(literal);
}

auto ConstraintSat::KeptHolding(int literal) const -> std::uint64_t {
  const std::uint64_t held = kept_[static_cast<std::size_t>(std::abs(literal))];
  return literal > 0 ? held : ~held;
}

void ConstraintSat::KeepFound(CaDiCaL::Solver& solver) {
  const std::uint64_t bit = std::uint64_t{1} << next_kept_;
  next_kept_ = (next_kept_ + 1) % 64;
  kept_valid_ |= bit;
  for (std::size_t variable = 1; variable < kept_.size(); ++variable) {
    if (solver.val(static_cast<int>(variable)) > 0) {
      kept_[variable] |= bit;
    } else {
      kept_[variable] &= ~bit;
    }
  }
}

auto ConstraintSat::Satisfiable(std::span<const CircuitLiteral> also) -> bool {
  if (std::ranges::contains(also, kFalseLiteral)) {
    return false;
  }
  CaDiCaL::Solver& solver = LoadedSolver();
  std::vector<int> assumed;
  assumed.reserve(also.size());
  std::uint64_t agreeing = kept_valid_;
  for (const CircuitLiteral literal : also) {
    assumed.push_back(Encode(literal));
    agreeing &= KeptHolding(assumed.back());
  }
  if (agreeing != 0) {
    return true;
  }
  for (const int literal : assumed) {
    solver.assume(literal);
  }
  if (!Solvable(solver)) {
    return false;
  }
  KeepFound(solver);
  return true;
}

auto ConstraintSat::Answers(
    std::span<const std::uint32_t> inputs,
    std::size_t limit) && -> std::optional<std::vector<std::vector<bool>>> {
  CaDiCaL::Solver& solver = LoadedSolver();
  std::vector<int> variables;
  variables.reserve(inputs.size());
  for (const std::uint32_t input : inputs) {
    variables.push_back(Encode(CircuitLiteral::Of(circuit_->InputNode(input))));
  }
  std::vector<std::vector<bool>> answers;
  while (Solvable(solver)) {
    if (answers.size() == limit) {
      return std::nullopt;
    }
    std::vector<bool> found;
    found.reserve(variables.size());
    for (const int variable : variables) {
      found.push_back(solver.val(variable) > 0);
    }
    for (std::size_t i = 0; i < variables.size(); ++i) {
      solver.add(found[i] ? -variables[i] : variables[i]);
    }
    solver.add(0);
    answers.push_back(std::move(found));
  }
  std::ranges::sort(answers);
  return answers;
}

}  // namespace lyra::runtime

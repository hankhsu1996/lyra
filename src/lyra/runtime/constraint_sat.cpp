#include "lyra/runtime/constraint_sat.hpp"

#include <algorithm>
#include <bit>
#include <cadical.hpp>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <limits>
#include <memory>
#include <optional>
#include <span>
#include <unordered_set>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_work.hpp"

namespace lyra::runtime {

namespace {

// CaDiCaL's answers to `solve`.
constexpr int kSatisfiable = 10;
constexpr int kUnsatisfiable = 20;

// What the solver does as visits of a term: a node of the circuit told to it, a
// question, which reads every variable it holds, and the memory its search
// reads, which it counts as ticks of a cache line each.
constexpr std::size_t kVisitsToANodeTold = 4;
constexpr std::size_t kVariablesToAVisit = 16;
constexpr std::size_t kTicksToAVisit = 16;

auto TicksOf(const CaDiCaL::Solver& solver) -> std::size_t {
  return static_cast<std::size_t>(solver.get_statistic_value("ticks"));
}

// Whether some assignment makes what the solver holds true, and each of
// `assumed` with it; none where telling takes more than `most_work`.
auto SolvableWithin(
    std::size_t most_work, CaDiCaL::Solver& solver,
    std::span<const int> assumed, RandomizeWork& work) -> std::optional<bool> {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().Randomizing().sat_questions;
  }
  // The solver takes a limit and what is assumed for one search at a time. One
  // that reaches the work left passes it, so what is left is spent and the call
  // stops; one that reaches only the most ticks the solver can be given goes
  // on.
  const std::size_t begun = work.Spent();
  while (work.Spent() - begun <= most_work) {
    work.Spend(
        1 + (static_cast<std::size_t>(solver.vars()) / kVariablesToAVisit));
    for (const int literal : assumed) {
      solver.assume(literal);
    }
    constexpr std::size_t kMostVisits =
        std::numeric_limits<int>::max() / kTicksToAVisit;
    const std::size_t left =
        most_work - std::min(most_work, work.Spent() - begun);
    solver.limit(
        "ticks", static_cast<int>(
                     std::min({kMostVisits, work.Left() + 1, left + 1}) *
                     kTicksToAVisit));
    const std::size_t before = TicksOf(solver);
    const int answer = solver.solve();
    work.Spend((TicksOf(solver) - before) / kTicksToAVisit);
    if (answer == kSatisfiable || answer == kUnsatisfiable) {
      return answer == kSatisfiable;
    }
  }
  return std::nullopt;
}

// The same, however much of the call's work it takes.
auto Solvable(
    CaDiCaL::Solver& solver, std::span<const int> assumed, RandomizeWork& work)
    -> bool {
  while (true) {
    if (const std::optional<bool> solvable =
            SolvableWithin(work.Left(), solver, assumed, work)) {
      return *solvable;
    }
  }
}

// What the assignment the solver just found gives each of `variables`.
auto ValuesFound(CaDiCaL::Solver& solver, std::span<const int> variables)
    -> std::vector<bool> {
  std::vector<bool> found;
  found.reserve(variables.size());
  for (const int variable : variables) {
    found.push_back(solver.val(variable) > 0);
  }
  return found;
}

// Decides some variables of a search for it: one of those not yet assigned,
// picked at random, either way at random. It makes as many decisions as there
// are such variables, so that chance has its say in each about once, and leaves
// the rest to the solver: a search that meets many conflicts is one that
// guessing does not bring to an end.
class RandomDecisions final : public CaDiCaL::ExternalPropagator {
 public:
  // Decides `variables` for `solver`, which has no other such object, while
  // this lives.
  RandomDecisions(
      CaDiCaL::Solver& solver, std::span<const int> variables, DrawRng& rng)
      : solver_(&solver), rng_(&rng), decisions_left_(variables.size()) {
    solver.connect_external_propagator(this);
    place_.assign(static_cast<std::size_t>(solver.vars()) + 1, std::nullopt);
    for (const int variable : variables) {
      Open(variable);
      solver.add_observed_var(variable);
    }
  }
  RandomDecisions(const RandomDecisions&) = delete;
  auto operator=(const RandomDecisions&) -> RandomDecisions& = delete;
  RandomDecisions(RandomDecisions&&) = delete;
  auto operator=(RandomDecisions&&) -> RandomDecisions& = delete;
  ~RandomDecisions() override {
    solver_->disconnect_external_propagator();
  }

  void notify_assignment(const std::vector<int>& literals) override {
    for (const int literal : literals) {
      const int variable = std::abs(literal);
      std::optional<std::size_t>& place = PlaceOf(variable);
      if (!place.has_value()) {
        continue;
      }
      PlaceOf(open_.back()) = place;
      open_[*place] = open_.back();
      open_.pop_back();
      place = std::nullopt;
      assigned_.push_back(variable);
    }
  }
  void notify_new_decision_level() override {
    levels_.push_back(assigned_.size());
  }
  void notify_backtrack(std::size_t level) override {
    if (level >= levels_.size()) {
      return;
    }
    while (assigned_.size() > levels_[level]) {
      Open(assigned_.back());
      assigned_.pop_back();
    }
    levels_.resize(level);
  }
  auto cb_check_found_model([[maybe_unused]] const std::vector<int>& model)
      -> bool override {
    return true;
  }
  auto cb_has_external_clause([[maybe_unused]] bool& is_forgettable)
      -> bool override {
    return false;
  }
  auto cb_add_external_clause_lit() -> int override {
    return 0;
  }
  auto cb_decide() -> int override {
    if (open_.empty() || decisions_left_ == 0) {
      return 0;
    }
    --decisions_left_;
    const int variable = open_[DrawBelow(*rng_, open_.size())];
    return DrawBelow(*rng_, 2) == 0 ? variable : -variable;
  }

 private:
  auto PlaceOf(int variable) -> std::optional<std::size_t>& {
    return place_[static_cast<std::size_t>(variable)];
  }
  void Open(int variable) {
    PlaceOf(variable) = open_.size();
    open_.push_back(variable);
  }

  CaDiCaL::Solver* solver_;
  DrawRng* rng_;
  std::size_t decisions_left_;
  // Those of the variables not assigned, and the place of each there, by
  // variable.
  std::vector<int> open_;
  std::vector<std::optional<std::size_t>> place_;
  // The others in the order they were assigned, and how many had been when each
  // decision was made.
  std::vector<int> assigned_;
  std::vector<std::size_t> levels_;
};

}  // namespace

ConstraintSat::ConstraintSat(
    const ConstraintCircuit& circuit, RandomizeWork& work)
    : circuit_(&circuit), work_(&work) {
}

ConstraintSat::~ConstraintSat() = default;

void ConstraintSat::Require(CircuitLiteral condition) {
  required_.push_back(condition);
}

void ConstraintSat::MakeSolver() {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().Randomizing().sat_solvers_built;
  }
  solver_ = std::make_unique<CaDiCaL::Solver>();
  // Simplifying a formula before searching it pays where the search is long.
  // The questions asked here are many and each is short, so it costs far
  // more than it saves.
  solver_->set("preprocesslight", 0);
  // Nor does it simplify between parts of a search. What that takes is in
  // none of the ticks it counts, so no limit would hold it.
  solver_->set("inprocessing", 0);
  // Trying assignments of one pattern before each search costs more than it
  // saves too. What the search guesses is false instead, which most of the
  // clauses that tie a gate to its inputs are satisfied by.
  solver_->set("lucky", 0);
  solver_->set("phase", 0);
}

auto ConstraintSat::LoadedSolver() -> CaDiCaL::Solver& {
  if (solver_ == nullptr) {
    MakeSolver();
  }
  if (variable_of_.empty()) {
    const int constant = solver_->declare_one_more_variable();
    solver_->add(-constant);
    solver_->add(0);
    variable_of_.emplace(kFalseLiteral.Node(), constant);
    kept_.resize(static_cast<std::size_t>(constant) + 1);
  }
  for (; told_ < required_.size(); ++told_) {
    const int literal = Encode(required_[told_]);
    solver_->add(literal);
    solver_->add(0);
    kept_valid_ &= KeptHolding(literal);
  }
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
  work_->Spend(cone.size() * kVisitsToANodeTold);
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
  if (!Solvable(solver, assumed, *work_)) {
    return false;
  }
  KeepFound(solver);
  return true;
}

auto ConstraintSat::JustificationOf(CaDiCaL::Solver& solver) const
    -> std::vector<bool> {
  std::vector<bool> justifies(circuit_->NodeCount(), false);
  for (const CircuitLiteral condition : required_) {
    justifies[condition.Node()] = true;
  }
  const auto holds = [&](CircuitLiteral literal) {
    return (solver.val(variable_of_.at(literal.Node())) > 0) !=
           literal.IsNegated();
  };
  // A gate is made after its inputs, so by the time a node is met backwards
  // every gate that could need it was. A true gate needs both its inputs, and a
  // false one a single false input: one needed anyway where there is one, else
  // the one made first, which tends to read less.
  for (std::uint32_t node = circuit_->NodeCount(); node-- > 1;) {
    if (!justifies[node] || circuit_->IsInput(node)) {
      continue;
    }
    const auto [left, right] = circuit_->FaninOf(node);
    if (holds(CircuitLiteral::Of(node))) {
      justifies[left.Node()] = true;
      justifies[right.Node()] = true;
      continue;
    }
    const bool left_is_enough = !holds(left);
    const bool right_is_enough = !holds(right);
    if ((left_is_enough && justifies[left.Node()]) ||
        (right_is_enough && justifies[right.Node()])) {
      continue;
    }
    const bool take_left =
        left_is_enough && (!right_is_enough || left.Node() < right.Node());
    justifies[(take_left ? left : right).Node()] = true;
  }
  return justifies;
}

auto ConstraintSat::Answers(
    std::span<const std::uint32_t> inputs, std::size_t limit,
    std::size_t most_work) && -> std::optional<std::vector<std::vector<bool>>> {
  CaDiCaL::Solver& solver = LoadedSolver();
  const std::vector<int> variables = VariablesOf(inputs);
  std::vector<std::vector<bool>> answers;
  if (!Solvable(solver, {}, *work_)) {
    return answers;
  }
  const std::size_t begun = work_->Spent();
  for (std::optional<bool> more = true; more != false;
       more = SolvableWithin(
           most_work - std::min(most_work, work_->Spent() - begun), solver, {},
           *work_)) {
    if (!more.has_value() || answers.size() == limit) {
      return std::nullopt;
    }
    // The inputs that justify nothing take any values together, so there are at
    // least two to their number of values, which passes `limit` once they are
    // as many as the bits it is written in. Looking walks the circuit, so it is
    // done each time the values found have doubled: few times where all are
    // listed, and at most twice as late as looking at each would be.
    if (std::has_single_bit(answers.size() + 1)) {
      const std::vector<bool> justifies = JustificationOf(solver);
      const auto free = std::ranges::count_if(inputs, [&](std::uint32_t input) {
        return !justifies[circuit_->InputNode(input)];
      });
      if (std::cmp_greater_equal(free, std::bit_width(limit))) {
        return std::nullopt;
      }
    }
    std::vector<bool> found = ValuesFound(solver, variables);
    for (std::size_t i = 0; i < variables.size(); ++i) {
      solver.add(found[i] ? -variables[i] : variables[i]);
    }
    solver.add(0);
    answers.push_back(std::move(found));
  }
  std::ranges::sort(answers);
  return answers;
}

auto ConstraintSat::AnswerAtRandom(
    std::span<const std::uint32_t> inputs,
    DrawRng& rng) && -> std::optional<std::vector<bool>> {
  // The solver is told how to search before it is told anything else. This is
  // how many conflicts there are at least from one start to the next.
  constexpr int kConflictsToAStart = 100;
  MakeSolver();
  solver_->set("restartint", kConflictsToAStart);
  CaDiCaL::Solver& solver = LoadedSolver();
  const std::vector<int> variables = VariablesOf(inputs);
  const RandomDecisions decisions(solver, variables, rng);
  if (!Solvable(solver, {}, *work_)) {
    return std::nullopt;
  }
  return ValuesFound(solver, variables);
}

auto ConstraintSat::VariablesOf(std::span<const std::uint32_t> inputs)
    -> std::vector<int> {
  std::vector<int> variables;
  variables.reserve(inputs.size());
  for (const std::uint32_t input : inputs) {
    variables.push_back(Encode(CircuitLiteral::Of(circuit_->InputNode(input))));
  }
  return variables;
}

}  // namespace lyra::runtime

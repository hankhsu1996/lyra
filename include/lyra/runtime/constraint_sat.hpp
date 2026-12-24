#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <span>
#include <unordered_map>
#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"

namespace CaDiCaL {
class Solver;
}

namespace lyra::runtime {

// Whether what is required of one constraint circuit can hold, asked again and
// again as more is required, of one solver instance that is told each
// requirement once and keeps what it learned between questions (CaDiCaL; Biere
// et al., SAT Competition 2024). The instance is made at the first question, so
// one nothing is asked of costs nothing. Which assignment the solver finds
// depends on what it learned before, so nothing drawn may read one: a question
// is answered yes or no, and where every value of some inputs is asked for, all
// of them come back in an order of their own.
class ConstraintSat {
 public:
  explicit ConstraintSat(const ConstraintCircuit& circuit);
  ConstraintSat(const ConstraintSat&) = delete;
  auto operator=(const ConstraintSat&) -> ConstraintSat& = delete;
  ConstraintSat(ConstraintSat&&) = delete;
  auto operator=(ConstraintSat&&) -> ConstraintSat& = delete;
  ~ConstraintSat();

  // Every assignment asked about from here on makes `condition` true.
  void Require(CircuitLiteral condition);

  // Whether some assignment makes everything required true, and each of `also`
  // with it, which this question alone asks.
  [[nodiscard]] auto Satisfiable(std::span<const CircuitLiteral> also) -> bool;

  // Every value of `inputs`, each in their order, that some assignment making
  // everything required true gives them, in increasing order; none where there
  // are more than `limit`. Each value found is ruled out before the solver is
  // asked again, by a clause over `inputs` alone, which uses the instance up.
  // Where bits of one found can take any values together, it alone shows how
  // many there are at least, so passing `limit` is often known after a few.
  [[nodiscard]] auto Answers(
      std::span<const std::uint32_t> inputs,
      std::size_t limit) && -> std::optional<std::vector<std::vector<bool>>>;

 private:
  // The solver, told everything required so far.
  [[nodiscard]] auto LoadedSolver() -> CaDiCaL::Solver&;
  // The solver's literal for `literal`, each gate it reads that the solver does
  // not hold yet stated to it.
  [[nodiscard]] auto Encode(CircuitLiteral literal) -> int;
  // Which of the assignments kept make the solver's literal `literal` true, a
  // bit for each.
  [[nodiscard]] auto KeptHolding(int literal) const -> std::uint64_t;
  // Keeps the assignment the solver just found, in place of the oldest where
  // as many are kept as a word has bits.
  void KeepFound(CaDiCaL::Solver& solver);
  // Nodes whose values in the assignment the solver just found are enough by
  // themselves to make everything required true, by node: whatever the others
  // hold, it stays true.
  [[nodiscard]] auto JustificationOf(CaDiCaL::Solver& solver) const
      -> std::vector<bool>;

  const ConstraintCircuit* circuit_;
  std::unique_ptr<CaDiCaL::Solver> solver_;
  // What is required, and how many of these the solver was told.
  std::vector<CircuitLiteral> required_;
  std::size_t told_ = 0;
  // The solver's variable for each node of the circuit it holds.
  std::unordered_map<std::uint32_t, int> variable_of_;
  // The last assignments found, one to a bit of each word: what each gives a
  // variable of the solver, by the variable; which of them make everything the
  // solver was told true; and which bit the next takes. A question one of those
  // agrees with is answered yes without asking the solver, all of them tried at
  // once. They decide only whether a question is asked, never its answer.
  std::vector<std::uint64_t> kept_;
  std::uint64_t kept_valid_ = 0;
  std::uint32_t next_kept_ = 0;
};

}  // namespace lyra::runtime

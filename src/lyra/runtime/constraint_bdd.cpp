#include "lyra/runtime/constraint_bdd.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <cudd.h>
#include <limits>
#include <map>
#include <mutex>
#include <optional>
#include <span>
#include <util.h>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/decision_order.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

namespace {

// The nodes `conjuncts` read in the order walks from each in turn finish them,
// every node after the nodes it reads. A gate joining conjuncts is among them
// only where a conjunct reads it.
auto FinishedFrom(
    const ConstraintCircuit& circuit, std::span<const CircuitLiteral> conjuncts)
    -> std::vector<std::uint32_t> {
  std::vector<std::uint32_t> finished;
  std::vector<bool> seen(circuit.NodeCount(), false);
  for (const CircuitLiteral conjunct : conjuncts) {
    std::vector<std::pair<std::uint32_t, bool>> stack{{conjunct.Node(), false}};
    while (!stack.empty()) {
      const auto [node, expanded] = stack.back();
      stack.pop_back();
      if (expanded) {
        finished.push_back(node);
        continue;
      }
      if (node == 0 || seen[node]) {
        continue;
      }
      seen[node] = true;
      stack.emplace_back(node, true);
      if (!circuit.IsInput(node)) {
        const auto [left, right] = circuit.FaninOf(node);
        stack.emplace_back(right.Node(), false);
        stack.emplace_back(left.Node(), false);
      }
    }
  }
  return finished;
}

// The conjunction of `conjuncts` as a draw of `drawn` sees it, numbered with
// the inputs it reads as `read` lists them and its gates as `finished` does.
auto Numbered(
    const ConstraintCircuit& circuit, std::span<const CircuitLiteral> conjuncts,
    std::span<const std::uint32_t> finished,
    std::span<const std::uint32_t> read, std::span<const std::uint32_t> drawn)
    -> NumberedDraw {
  std::vector<bool> is_drawn(circuit.InputCount(), false);
  for (const std::uint32_t input : drawn) {
    is_drawn[input] = true;
  }
  NumberedDraw out;
  std::vector<std::uint32_t> number(circuit.NodeCount(), 0);
  std::uint32_t numbered = 0;
  // Each drawn bit's level is how many drawn bits come before it.
  std::vector<std::uint32_t> level_of(circuit.InputCount(), 0);
  std::uint32_t levels = 0;
  const auto place = [&](std::uint32_t input) {
    number[circuit.InputNode(input)] = ++numbered;
    out.condition.drawn.push_back(is_drawn[input]);
    level_of[input] = levels;
    levels += is_drawn[input] ? 1 : 0;
  };
  for (const std::uint32_t input : read) {
    place(input);
  }
  // Then the drawn bits it does not read, as the draw lists them.
  for (const std::uint32_t input : drawn) {
    if (number[circuit.InputNode(input)] == 0) {
      place(input);
    }
  }
  out.level_of_drawn.reserve(drawn.size());
  for (const std::uint32_t input : drawn) {
    out.level_of_drawn.push_back(level_of[input]);
  }
  const auto literal = [&](CircuitLiteral l) {
    return (number[l.Node()] << 1U) | (l.IsNegated() ? 1U : 0U);
  };
  for (const std::uint32_t node : finished) {
    if (!circuit.IsInput(node)) {
      number[node] = ++numbered;
      const auto [left, right] = circuit.FaninOf(node);
      out.condition.words.push_back(literal(left));
      out.condition.words.push_back(literal(right));
    }
  }
  out.condition.conjuncts.reserve(conjuncts.size());
  for (const CircuitLiteral conjunct : conjuncts) {
    out.condition.conjuncts.push_back(literal(conjunct));
  }
  return out;
}

}  // namespace

auto ScheduledConditionOf(
    const ConstraintCircuit& circuit, CircuitLiteral condition,
    std::span<const std::uint32_t> drawn, std::span<const std::uint32_t> order)
    -> NumberedDraw {
  const std::vector<CircuitLiteral> conjuncts =
      ScheduleOf(circuit, circuit.ConjunctsOf(condition));
  const std::vector<std::uint32_t> finished = FinishedFrom(circuit, conjuncts);
  std::vector<bool> is_read(circuit.NodeCount(), false);
  for (const std::uint32_t node : finished) {
    is_read[node] = true;
  }
  std::vector<std::uint32_t> read;
  for (const std::uint32_t input : order) {
    if (is_read[circuit.InputNode(input)]) {
      read.push_back(input);
    }
  }
  return Numbered(circuit, conjuncts, finished, read, drawn);
}

namespace {

// How many entries the package's table of computed results starts with; it
// grows as the build finds it useful.
constexpr unsigned int kFirstCacheSlots = 1024;
// More than the package ever holds for each node a build may make -- the node,
// its share of the unique table, and the computed results kept beside it -- and
// for each variable, and for the whole.
constexpr std::size_t kBytesToANode = 256;
constexpr std::size_t kBytesToAVariable = std::size_t{1} << 12U;
constexpr std::size_t kBytesToAManager = std::size_t{1} << 20U;

// A manager of its own, so how the diagram grows follows from the condition
// alone: no node another diagram left, and no reordering of the levels.
//
// It keeps every node made. Which nodes a table of computed results still
// answers for depends on where in memory they lie, so nodes let go would be
// made again in some runs and not in others, while with all of them kept the
// ones there are follow from the operations done.
class Manager {
 public:
  Manager(std::uint32_t variables, std::size_t node_budget)
      : dd_(Init(variables, node_budget)) {
    if (dd_ == nullptr) {
      throw SimulationError::LimitOfTheTool(
          "'randomize' ran out of memory solving its constraints");
    }
    Cudd_AutodynDisable(dd_);
    Cudd_DisableGarbageCollection(dd_);
    Cudd_RegisterOutOfMemoryCallback(dd_, Cudd_OutOfMemSilent);
  }
  Manager(const Manager&) = delete;
  auto operator=(const Manager&) -> Manager& = delete;
  Manager(Manager&&) = delete;
  auto operator=(Manager&&) -> Manager& = delete;
  ~Manager() {
    Cudd_Quit(dd_);
  }
  [[nodiscard]] auto Get() const -> DdManager* {
    return dd_;
  }

 private:
  // The package ends the process where an allocation fails unless told
  // otherwise, so it is told to answer nothing instead, before its first
  // allocation; the failure then stops the simulation as any other would.
  //
  // Its tables start small and grow with the diagram, so a condition of a few
  // nodes costs a few nodes' work to build. The memory it may take is set by
  // the budget rather than by what the machine allows, and past what the budget
  // needs, since reaching it would have it let nodes go.
  static auto Init(std::uint32_t variables, std::size_t node_budget)
      -> DdManager* {
    static std::once_flag silenced;
    std::call_once(silenced, [] { MMoutOfMemory = Cudd_OutOfMemSilent; });
    return Cudd_Init(
        variables, 0, CUDD_UNIQUE_SLOTS, kFirstCacheSlots,
        kBytesToAManager + (variables * kBytesToAVariable) +
            (node_budget * kBytesToANode));
  }

  DdManager* dd_;
};

// Stops the simulation unless an operation that answered nothing stopped at
// the limit it was given, which is how a condition too large for the budget
// ends.
void CheckStoppedAtLimit(DdManager* dd) {
  const Cudd_ErrorType error = Cudd_ReadErrorCode(dd);
  if (error == CUDD_MEMORY_OUT) {
    throw SimulationError::LimitOfTheTool(
        "'randomize' ran out of memory solving its constraints");
  }
  if (error != CUDD_TOO_MANY_NODES && error != CUDD_NO_ERROR) {
    throw InternalError(
        "ConstraintBdd: the decision-diagram package failed -- please report "
        "this as a bug");
  }
}

}  // namespace

auto ConstraintBdd::BuildOf(
    const NumberedCondition& condition, std::size_t node_budget,
    PartPastBudget part, RandomizeWork& work) -> std::optional<ConstraintBdd> {
  const bool whole_only = part == PartPastBudget::kEndsTheBuild;
  // The package swaps one process-wide allocation hook in and out around its
  // allocations, whichever manager makes them, so two builds never run at
  // once.
  static std::mutex building;
  const std::scoped_lock lock(building);
  const auto variables = static_cast<std::uint32_t>(condition.drawn.size());
  const Manager manager(variables, node_budget);
  DdManager* const dd = manager.Get();
  const auto is_gate = [&](std::uint32_t node) { return node > variables; };

  // Each numbered node's function, or none where it did not fit the budget.
  std::vector<DdNode*> of(
      1 + variables + (condition.words.size() / 2), nullptr);
  of[0] = Cudd_ReadLogicZero(dd);
  for (std::uint32_t v = 0; v < variables; ++v) {
    of[1 + v] = Cudd_bddIthVar(dd, static_cast<int>(v));
  }
  // Whether a node's function fit the budget.
  std::vector<bool> fits(of.size(), true);
  // How many gates and conjuncts still to be built read each node.
  std::vector<std::uint32_t> readers(of.size(), 0);
  for (auto node = 1 + variables; node < of.size(); ++node) {
    const auto [left, right] = condition.FaninOf(node);
    ++readers[left >> 1U];
    ++readers[right >> 1U];
  }
  for (const std::uint32_t word : condition.conjuncts) {
    ++readers[word >> 1U];
  }
  const auto read = [&](std::uint32_t word) {
    DdNode* const f = of[word >> 1U];
    return (word & 1U) != 0 ? Cudd_Not(f) : f;
  };
  // The nodes made are counted from here, so the variables' own are not among
  // them.
  const std::size_t of_variables = Cudd_ReadKeys(dd);
  const auto made = [&]() -> std::size_t {
    return Cudd_ReadKeys(dd) - of_variables;
  };
  // How many may be made before what is being built is taken not to fit.
  std::size_t most_made = node_budget;
  // What `operation` gives, handed how many nodes it may add, or none where it
  // would make more. The package's own limit is on the nodes in use, so those
  // it made and no longer uses are allowed for. A termination callback could
  // count the nodes made, but the package also asks one after so many misses of
  // a cache keyed by address, so where it stopped would differ between runs,
  // and with it what a call draws.
  const auto within_limit = [&](const auto& operation) -> DdNode* {
    if (made() >= most_made) {
      return nullptr;
    }
    constexpr std::size_t kMost = std::numeric_limits<unsigned int>::max() / 4;
    DdNode* const f = operation(
        static_cast<unsigned int>(
            std::min(kMost, most_made - made() + Cudd_ReadDead(dd))));
    if (f == nullptr) {
      CheckStoppedAtLimit(dd);
      Cudd_ClearErrorCode(dd);
      return nullptr;
    }
    Cudd_Ref(f);
    // The package looks at the limit only as it makes nodes, some at a time.
    return made() > most_made ? nullptr : f;
  };
  const auto conjoin = [&](DdNode* a, DdNode* b) -> DdNode* {
    return within_limit(
        [&](unsigned int limit) { return Cudd_bddAndLimit(dd, a, b, limit); });
  };
  // `f` with the variables of `indices` summed out.
  const auto sum_out = [&](DdNode* f, std::vector<int> indices) -> DdNode* {
    return within_limit([&](unsigned int limit) -> DdNode* {
      DdNode* const cube = Cudd_IndicesToCube(
          dd, indices.data(), static_cast<int>(indices.size()));
      if (cube == nullptr) {
        return nullptr;
      }
      Cudd_Ref(cube);
      return Cudd_bddExistAbstractLimit(dd, f, cube, limit);
    });
  };

  // How many of the conjuncts, each an OR of parts, have each node as a part.
  // A gate that is itself an OR of parts is walked once, whichever conjuncts
  // read it.
  std::vector<std::uint32_t> part_of(of.size(), 0);
  std::vector<std::uint32_t> ors;
  const auto add_or = [&](std::uint32_t word) {
    if ((word & 1U) != 0 && is_gate(word >> 1U)) {
      ors.push_back(word >> 1U);
    }
  };
  std::ranges::for_each(condition.conjuncts, add_or);
  while (!ors.empty()) {
    const auto [left, right] = condition.FaninOf(ors.back());
    ors.pop_back();
    for (const std::uint32_t part : {left, right}) {
      if (part_of[part >> 1U]++ == 0) {
        add_or(part ^ 1U);
      }
    }
  }

  // The conjuncts joined one at a time, each built just before it is joined. A
  // gate that reads one that did not fit does not fit either; a conjunct that
  // does not fit, or whose joining does not, is left out, so what is built
  // holds every value the condition does.
  //
  // A part of several conjuncts that does not fit is a variable of its own
  // instead, one value in all of them, summed out once none is left to join
  // (a cutpoint; Kuehlmann and Krohm, DAC 1997). What the conjuncts ask of
  // everything else then stays, as where a product guards two constraints of
  // one value.
  bool exact = true;
  struct Cutpoint {
    std::uint32_t node;
    int variable;
  };
  std::vector<Cutpoint> cutpoints;
  // Where a conjunct may be left out, each may take half of what may still be
  // made: one conjunct entangled with what is joined would otherwise take what
  // every conjunct after it needs, and each conjunct left out divides how often
  // a draw holds (as image computation bounds each cluster of a partitioned
  // relation; Ranjan et al., IWLS 1995). So may what reads a cutpoint, whose
  // part has taken all its conjunct was allowed.
  const auto allow_half = [&] {
    if (!whole_only) {
      const std::size_t so_far = std::min(made(), node_budget);
      most_made = so_far + ((node_budget - so_far + 1) / 2);
    }
  };
  std::vector<bool> visited(of.size(), false);
  std::vector<std::uint32_t> cone;
  const auto build_cone = [&](std::uint32_t top) {
    cone.clear();
    std::vector<std::uint32_t> walk{top};
    while (!walk.empty()) {
      const std::uint32_t node = walk.back();
      walk.pop_back();
      if (!is_gate(node) || visited[node]) {
        continue;
      }
      visited[node] = true;
      cone.push_back(node);
      const auto [left, right] = condition.FaninOf(node);
      walk.push_back(left >> 1U);
      walk.push_back(right >> 1U);
    }
    // Gates are numbered after the nodes they read.
    std::ranges::sort(cone);
    for (const std::uint32_t node : cone) {
      const auto [left, right] = condition.FaninOf(node);
      fits[node] = fits[left >> 1U] && fits[right >> 1U];
      if (fits[node]) {
        of[node] = conjoin(read(left), read(right));
        fits[node] = of[node] != nullptr;
      }
      if (!fits[node] && part_of[node] > 1) {
        DdNode* const variable = Cudd_bddNewVar(dd);
        if (variable == nullptr) {
          CheckStoppedAtLimit(dd);
        } else {
          Cudd_Ref(variable);
          of[node] = variable;
          fits[node] = true;
          exact = false;
          cutpoints.push_back(
              {.node = node,
               .variable = static_cast<int>(Cudd_NodeReadIndex(variable))});
          allow_half();
        }
      }
      --readers[left >> 1U];
      --readers[right >> 1U];
    }
  };
  DdNode* whole = Cudd_ReadOne(dd);
  for (const std::uint32_t word : condition.conjuncts) {
    allow_half();
    build_cone(word >> 1U);
    DdNode* const joined =
        fits[word >> 1U] ? conjoin(whole, read(word)) : nullptr;
    if (whole_only && (joined == nullptr || !exact)) {
      work.Spend(made());
      return std::nullopt;
    }
    --readers[word >> 1U];
    if (joined == nullptr) {
      exact = false;
    } else {
      whole = joined;
    }
    std::erase_if(cutpoints, [&](const Cutpoint& cut) {
      if (readers[cut.node] != 0) {
        return false;
      }
      DdNode* const summed = sum_out(whole, {cut.variable});
      if (summed == nullptr) {
        return false;
      }
      whole = summed;
      return true;
    });
  }
  most_made = node_budget;

  // The other inputs summed out: true wherever some value of them makes the
  // condition true. What is left decides drawn bits alone, each at its level
  // among them. Where summing them out passes the budget, every value of the
  // drawn bits is held.
  std::vector<int> others;
  for (const Cutpoint& cut : cutpoints) {
    others.push_back(cut.variable);
  }
  std::vector<std::uint32_t> level_of(variables, 0);
  std::uint32_t levels = 0;
  for (std::uint32_t v = 0; v < variables; ++v) {
    if (condition.drawn[v]) {
      level_of[v] = levels++;
    } else {
      others.push_back(static_cast<int>(v));
    }
  }
  DdNode* projected = sum_out(whole, std::move(others));
  work.Spend(made());
  if (projected == nullptr) {
    if (whole_only) {
      return std::nullopt;
    }
    exact = false;
    projected = Cudd_ReadOne(dd);
  }

  // The diagram copied out with each negated edge carried down to the
  // terminals, so it reads without the package, and counted bottom up.
  ConstraintBdd out;
  out.exact_ = exact;
  out.levels_ = levels;
  out.nodes_ = {
      Node{.level = out.levels_, .low = 0, .high = 0},
      Node{.level = out.levels_, .low = 1, .high = 1}};
  out.counts_ = {Natural{}, Natural{1}};
  std::map<std::pair<DdNode*, bool>, std::uint32_t> copied;
  // A node read through an edge that may be negated.
  struct Visit {
    DdNode* node;
    bool negated;
    bool children_copied;
  };
  std::vector<Visit> stack{
      {.node = Cudd_Regular(projected),
       .negated = Cudd_IsComplement(projected) != 0,
       .children_copied = false}};
  const auto copy_of = [&](DdNode* node, bool negated) -> std::uint32_t {
    if (Cudd_IsConstant(node) != 0) {
      // The constant node is true, and false read negated.
      return negated ? 0 : 1;
    }
    return copied.at({node, negated});
  };
  while (!stack.empty()) {
    const auto [node, negated, children_copied] = stack.back();
    stack.pop_back();
    if (Cudd_IsConstant(node) != 0 || copied.contains({node, negated})) {
      continue;
    }
    DdNode* const then_child = Cudd_T(node);
    DdNode* const else_child = Cudd_E(node);
    const bool then_negated = negated != (Cudd_IsComplement(then_child) != 0);
    const bool else_negated = negated != (Cudd_IsComplement(else_child) != 0);
    if (!children_copied) {
      stack.push_back(
          {.node = node, .negated = negated, .children_copied = true});
      stack.push_back(
          {.node = Cudd_Regular(then_child),
           .negated = then_negated,
           .children_copied = false});
      stack.push_back(
          {.node = Cudd_Regular(else_child),
           .negated = else_negated,
           .children_copied = false});
      continue;
    }
    const std::uint32_t high = copy_of(Cudd_Regular(then_child), then_negated);
    const std::uint32_t low = copy_of(Cudd_Regular(else_child), else_negated);
    const std::uint32_t level = level_of[Cudd_NodeReadIndex(node)];
    const auto weight = [&](std::uint32_t child) {
      return out.counts_[child].ShiftedLeft(
          out.nodes_[child].level - level - 1);
    };
    out.counts_.push_back(weight(low) + weight(high));
    out.nodes_.push_back(Node{.level = level, .low = low, .high = high});
    copied.emplace(
        std::pair{node, negated},
        static_cast<std::uint32_t>(out.nodes_.size() - 1));
  }
  out.root_ = copy_of(Cudd_Regular(projected), Cudd_IsComplement(projected));
  return out;
}

auto ConstraintBdd::HeldBytes() const -> std::size_t {
  std::size_t bytes = nodes_.size() * sizeof(Node);
  for (const Natural& count : counts_) {
    bytes += count.HeldBytes();
  }
  return bytes;
}

auto ConstraintBdd::Empty() const -> bool {
  return root_ == 0;
}

auto ConstraintBdd::Count() const -> Natural {
  // The levels above the root take either value.
  return counts_[root_].ShiftedLeft(nodes_[root_].level);
}

auto ConstraintBdd::Draw(DrawRng& rng) const -> std::vector<bool> {
  if (Empty()) {
    throw InternalError(
        "ConstraintBdd: a draw from a condition nothing makes true -- please "
        "report this as a bug");
  }
  std::vector<bool> bits(levels_, false);
  // A number below how many values the diagram holds names one of them: the
  // levels a branch skips take its low bits, and each node takes its low
  // branch where the number falls among the values below it, which keeps
  // every value one number.
  const std::uint32_t above = nodes_[root_].level;
  Natural rank = Natural::DrawBelow(rng, Count());
  const auto take_free = [&](std::uint32_t from, std::uint32_t count) {
    const std::vector<bool> free = rank.TakeLowBits(count);
    for (std::uint32_t i = 0; i < count; ++i) {
      bits[from + i] = free[i];
    }
  };
  take_free(0, above);
  std::uint32_t node = root_;
  while (node > 1) {
    const Node& at = nodes_[node];
    const std::uint32_t low_gap = nodes_[at.low].level - at.level - 1;
    const Natural low_weight = counts_[at.low].ShiftedLeft(low_gap);
    std::uint32_t next = at.low;
    if (rank < low_weight) {
      bits[at.level] = false;
    } else {
      rank = rank - low_weight;
      bits[at.level] = true;
      next = at.high;
    }
    take_free(at.level + 1, nodes_[next].level - at.level - 1);
    node = next;
  }
  return bits;
}

}  // namespace lyra::runtime

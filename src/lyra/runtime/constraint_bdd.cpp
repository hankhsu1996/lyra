#include "lyra/runtime/constraint_bdd.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <cudd.h>
#include <functional>
#include <map>
#include <mutex>
#include <numeric>
#include <optional>
#include <span>
#include <util.h>
#include <utility>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

auto CanonicalConditionOf(
    const ConstraintCircuit& circuit, CircuitLiteral condition,
    std::span<const std::uint32_t> drawn) -> CanonicalDraw {
  std::vector<std::int64_t> drawn_at(circuit.InputCount(), -1);
  for (std::size_t i = 0; i < drawn.size(); ++i) {
    drawn_at[drawn[i]] = static_cast<std::int64_t>(i);
  }
  // How far each gate of the condition lies above the inputs, the longest way
  // down, from a walk's finishing order: every node after the nodes it reads.
  std::vector<std::uint32_t> depth(circuit.NodeCount(), 0);
  {
    std::vector<bool> seen(circuit.NodeCount(), false);
    std::vector<std::pair<std::uint32_t, bool>> stack{
        {condition.Node(), false}};
    while (!stack.empty()) {
      const auto [node, expanded] = stack.back();
      stack.pop_back();
      if (expanded) {
        const auto [left, right] = circuit.FaninOf(node);
        depth[node] = 1 + std::max(depth[left.Node()], depth[right.Node()]);
        continue;
      }
      if (node == 0 || seen[node] || circuit.IsInput(node)) {
        continue;
      }
      seen[node] = true;
      stack.emplace_back(node, true);
      const auto [left, right] = circuit.FaninOf(node);
      stack.emplace_back(right.Node(), false);
      stack.emplace_back(left.Node(), false);
    }
  }
  // A walk that takes a gate's deeper input before the other, its left one
  // where neither is deeper.
  const auto deeper_first = [&](std::uint32_t node) {
    const auto [left, right] = circuit.FaninOf(node);
    return depth[right.Node()] > depth[left.Node()] ? std::pair{right, left}
                                                    : std::pair{left, right};
  };
  // The condition as the conjunction of its conjuncts: the gates an unnegated
  // edge from the condition reaches through unnegated edges join them, and
  // whatever such a gate reads that is not another of them is one, listed as a
  // walk from the condition meets them, deeper first.
  std::vector<CircuitLiteral> conjuncts;
  {
    std::vector<bool> met(2 * std::size_t{circuit.NodeCount()}, false);
    std::vector<CircuitLiteral> walk{condition};
    while (!walk.empty()) {
      const CircuitLiteral literal = walk.back();
      walk.pop_back();
      const std::size_t index =
          (2 * std::size_t{literal.Node()}) + (literal.IsNegated() ? 1 : 0);
      if (met[index]) {
        continue;
      }
      met[index] = true;
      const std::uint32_t node = literal.Node();
      if (literal.IsNegated() || node == 0 || circuit.IsInput(node)) {
        conjuncts.push_back(literal);
        continue;
      }
      const auto [first, second] = deeper_first(node);
      walk.push_back(second);
      walk.push_back(first);
    }
  }
  // The inputs each conjunct reads, in the order a walk from it, deeper first,
  // reaches them.
  std::vector<std::vector<std::uint32_t>> reads(conjuncts.size());
  {
    std::vector<std::size_t> walked_for(circuit.NodeCount(), conjuncts.size());
    for (std::size_t c = 0; c < conjuncts.size(); ++c) {
      std::vector<std::uint32_t> walk{conjuncts[c].Node()};
      while (!walk.empty()) {
        const std::uint32_t node = walk.back();
        walk.pop_back();
        if (node == 0 || walked_for[node] == c) {
          continue;
        }
        walked_for[node] = c;
        if (circuit.IsInput(node)) {
          reads[c].push_back(node);
          continue;
        }
        const auto [first, second] = deeper_first(node);
        walk.push_back(second.Node());
        walk.push_back(first.Node());
      }
    }
  }
  // The inputs in the order a diagram decides them. The conjuncts are walked
  // deepest first, and each places the inputs no conjunct before it read
  // beside the input its walk reaches nearest them that is already placed:
  // after the one it reached just before them, or where it reached none
  // before, ahead of the first it reaches after; only a conjunct that reads
  // nothing placed adds its inputs at the end. A value and the sum it equals
  // then stand bit by bit beside the sum's operands however deep its carries
  // run, and the two operands of a comparison stay side by side whatever bound
  // each alone is given.
  constexpr std::uint32_t kNone = ~std::uint32_t{0};
  std::vector<std::uint32_t> after(circuit.NodeCount(), kNone);
  std::vector<std::uint32_t> before(circuit.NodeCount(), kNone);
  std::uint32_t first_input = kNone;
  std::uint32_t last_input = kNone;
  const auto link = [&](std::uint32_t input, std::uint32_t previous,
                        std::uint32_t next) {
    before[input] = previous;
    after[input] = next;
    (previous == kNone ? first_input : after[previous]) = input;
    (next == kNone ? last_input : before[next]) = input;
  };
  std::vector<std::size_t> deepest_first(conjuncts.size());
  std::ranges::iota(deepest_first, std::size_t{0});
  std::ranges::stable_sort(
      deepest_first, std::ranges::greater{},
      [&](std::size_t c) { return depth[conjuncts[c].Node()]; });
  std::vector<bool> placed(circuit.NodeCount(), false);
  std::vector<std::uint32_t> leading;
  for (const std::size_t c : deepest_first) {
    std::uint32_t previous = kNone;
    for (const std::uint32_t input : reads[c]) {
      if (placed[input]) {
        for (const std::uint32_t lead : leading) {
          link(lead, before[input], input);
        }
        leading.clear();
        previous = input;
      } else if (previous == kNone) {
        placed[input] = true;
        leading.push_back(input);
      } else {
        placed[input] = true;
        link(input, previous, after[previous]);
        previous = input;
      }
    }
    for (const std::uint32_t lead : leading) {
      link(lead, last_input, kNone);
    }
    leading.clear();
  }
  // The conjuncts in turn, each next the one reading fewest inputs that none
  // before it reads, the first listed where several tie, so an input enters
  // the joined diagram as late as it can and the conjuncts reading it follow
  // close behind.
  {
    std::vector<bool> read_before(circuit.NodeCount(), false);
    std::vector<bool> scheduled(conjuncts.size(), false);
    std::vector<CircuitLiteral> schedule;
    schedule.reserve(conjuncts.size());
    while (schedule.size() < conjuncts.size()) {
      std::size_t next = conjuncts.size();
      std::size_t fewest = 0;
      for (std::size_t c = 0; c < conjuncts.size(); ++c) {
        if (scheduled[c]) {
          continue;
        }
        const auto unread = static_cast<std::size_t>(
            std::ranges::count(reads[c], false, [&](std::uint32_t input) {
              return static_cast<bool>(read_before[input]);
            }));
        if (next == conjuncts.size() || unread < fewest) {
          next = c;
          fewest = unread;
        }
      }
      scheduled[next] = true;
      for (const std::uint32_t input : reads[next]) {
        read_before[input] = true;
      }
      schedule.push_back(conjuncts[next]);
    }
    conjuncts = std::move(schedule);
  }
  // The walks' finishing order, from each conjunct in turn: every node after
  // the nodes it reads. A gate joining conjuncts is in it only where a
  // conjunct reads it.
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
  std::vector<std::uint32_t> gate_at(circuit.NodeCount(), 0);
  std::uint32_t gates = 0;
  for (const std::uint32_t node : finished) {
    if (!circuit.IsInput(node)) {
      gate_at[node] = gates++;
    }
  }
  // The inputs the condition reads in their order, then the drawn bits it does
  // not read, as the draw lists them.
  std::vector<std::uint32_t> input_at(circuit.NodeCount(), 0);
  CanonicalDraw out;
  const auto place = [&](std::uint32_t node) {
    input_at[node] = static_cast<std::uint32_t>(out.condition.drawn.size());
    out.condition.drawn.push_back(drawn_at[circuit.InputIndex(node)] >= 0);
  };
  for (std::uint32_t input = first_input; input != kNone;
       input = after[input]) {
    place(input);
  }
  out.condition.read = static_cast<std::uint32_t>(out.condition.drawn.size());
  for (const std::uint32_t input : drawn) {
    const std::uint32_t node = circuit.InputNode(input);
    if (!placed[node]) {
      placed[node] = true;
      place(node);
    }
  }
  const auto inputs = static_cast<std::uint32_t>(out.condition.drawn.size());
  // Each drawn bit's level is how many drawn bits come before it.
  std::vector<std::uint32_t> level_at(inputs, 0);
  std::uint32_t levels = 0;
  for (std::uint32_t i = 0; i < inputs; ++i) {
    level_at[i] = levels;
    levels += out.condition.drawn[i] ? 1 : 0;
  }
  out.level_of_drawn.reserve(drawn.size());
  for (const std::uint32_t input : drawn) {
    out.level_of_drawn.push_back(level_at[input_at[circuit.InputNode(input)]]);
  }
  const auto number = [&](std::uint32_t node) -> std::uint32_t {
    if (node == 0) {
      return 0;
    }
    if (circuit.IsInput(node)) {
      return 1 + input_at[node];
    }
    return 1 + inputs + gate_at[node];
  };
  const auto literal = [&](CircuitLiteral l) {
    return (number(l.Node()) << 1U) | (l.IsNegated() ? 1U : 0U);
  };
  for (const std::uint32_t node : finished) {
    if (!circuit.IsInput(node)) {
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

auto CanonicalCondition::Hash::operator()(
    const CanonicalCondition& condition) const -> std::size_t {
  std::size_t seed = 0;
  base::HashField(seed, condition.drawn);
  for (const std::uint32_t word : condition.words) {
    base::HashCombine(seed, word);
  }
  for (const std::uint32_t conjunct : condition.conjuncts) {
    base::HashCombine(seed, conjunct);
  }
  return seed;
}

auto Instantiate(
    const CanonicalCondition& condition, ConstraintCircuit& circuit)
    -> CircuitLiteral {
  const auto nodes = static_cast<std::uint32_t>(
      1 + condition.drawn.size() + (condition.words.size() / 2));
  std::vector<CircuitLiteral> of{kFalseLiteral};
  of.reserve(nodes);
  for (std::size_t v = 0; v < condition.drawn.size(); ++v) {
    of.push_back(circuit.Input());
  }
  const auto read = [&](std::uint32_t word) {
    const CircuitLiteral f = of[word >> 1U];
    return (word & 1U) != 0 ? f.Negated() : f;
  };
  for (auto node = static_cast<std::uint32_t>(of.size()); node < nodes;
       ++node) {
    const auto [left, right] = condition.FaninOf(node);
    of.push_back(circuit.And(read(left), read(right)));
  }
  CircuitLiteral whole = kTrueLiteral;
  for (const std::uint32_t conjunct : condition.conjuncts) {
    whole = circuit.And(whole, read(conjunct));
  }
  return whole;
}

namespace {

// How many entries the package's table of computed results starts with; it
// grows as the build finds it useful.
constexpr unsigned int kFirstCacheSlots = 1024;
// What the package may hold for each node the budget allows: the node, its
// share of the unique table, and the computed results kept beside it.
constexpr std::size_t kBytesPerBudgetedNode = 256;

// A manager of its own, so how the diagram grows follows from the condition
// alone: no node another diagram left, and no reordering of the levels.
class Manager {
 public:
  Manager(std::uint32_t variables, std::size_t node_budget)
      : dd_(Init(variables, node_budget)) {
    if (dd_ == nullptr) {
      throw SimulationError::LimitOfTheTool(
          "'randomize' ran out of memory solving its constraints");
    }
    Cudd_AutodynDisable(dd_);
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
  // Its tables start small and grow with the diagram, toward a memory target
  // set by the budget rather than by what the machine allows, so a condition
  // of a few nodes costs a few nodes' work to build.
  static auto Init(std::uint32_t variables, std::size_t node_budget)
      -> DdManager* {
    static std::once_flag silenced;
    std::call_once(silenced, [] { MMoutOfMemory = Cudd_OutOfMemSilent; });
    return Cudd_Init(
        variables, 0, CUDD_UNIQUE_SLOTS, kFirstCacheSlots,
        node_budget * kBytesPerBudgetedNode);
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

auto ConstraintBdd::Build(
    const CanonicalCondition& condition, std::size_t node_budget)
    -> ConstraintBdd {
  // The package swaps one process-wide allocation hook in and out around its
  // allocations, whichever manager makes them, so two builds never run at
  // once.
  static std::mutex building;
  const std::scoped_lock lock(building);
  const auto variables = static_cast<std::uint32_t>(condition.drawn.size());
  const Manager manager(variables, node_budget);
  DdManager* const dd = manager.Get();
  const auto is_gate = [&](std::uint32_t node) { return node > variables; };

  // Each numbered node's function, referenced while some later gate still
  // reads it, or none where it did not fit the budget.
  std::vector<DdNode*> of(
      1 + variables + (condition.words.size() / 2), nullptr);
  of[0] = Cudd_ReadLogicZero(dd);
  for (std::uint32_t v = 0; v < variables; ++v) {
    of[1 + v] = Cudd_bddIthVar(dd, static_cast<int>(v));
  }
  // Whether a node's function fit the budget.
  std::vector<bool> fits(of.size(), true);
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
  const auto release = [&](std::uint32_t word) {
    const std::uint32_t node = word >> 1U;
    if (is_gate(node) && --readers[node] == 0 && of[node] != nullptr) {
      Cudd_RecursiveDeref(dd, of[node]);
      of[node] = nullptr;
    }
  };
  // Live nodes are counted from here, so the variables' own nodes are not
  // charged to the condition.
  const std::int64_t baseline = Cudd_ReadNodeCount(dd);
  const auto room = [&]() -> std::optional<unsigned int> {
    const std::int64_t live = Cudd_ReadNodeCount(dd) - baseline;
    if (live >= static_cast<std::int64_t>(node_budget)) {
      return std::nullopt;
    }
    return static_cast<unsigned int>(
        static_cast<std::int64_t>(node_budget) - live);
  };
  // `a` and `b` together, or none where that passes the budget.
  const auto conjoin = [&](DdNode* a, DdNode* b) -> DdNode* {
    const std::optional<unsigned int> limit = room();
    DdNode* const f =
        limit.has_value() ? Cudd_bddAndLimit(dd, a, b, *limit) : nullptr;
    if (f == nullptr) {
      CheckStoppedAtLimit(dd);
      Cudd_ClearErrorCode(dd);
      return nullptr;
    }
    Cudd_Ref(f);
    return f;
  };

  // The conjuncts joined one at a time, each built just before it is joined
  // and let go once joined, so the budget holds what is joined so far and the
  // one conjunct being added rather than every conjunct at once. A gate that
  // reads one that did not fit does not fit either; a conjunct that does not
  // fit, or whose joining passes the budget, is left out, so what is built
  // holds every value the condition does.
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
      release(left);
      release(right);
    }
  };
  // A conjunct whose joining grows the diagram by more than its own diagram
  // and its share of the budget left is left out as well: one conjunct
  // entangled with what is joined would otherwise spend the budget every
  // conjunct after it needs, and each conjunct left out divides how often a
  // draw holds (as image computation bounds each cluster of a partitioned
  // relation; Ranjan et al., IWLS 1995).
  bool exact = true;
  DdNode* whole = Cudd_ReadOne(dd);
  Cudd_Ref(whole);
  std::int64_t whole_size = Cudd_DagSize(whole);
  const std::vector<std::uint32_t>& conjuncts = condition.conjuncts;
  for (std::size_t at = 0; at < conjuncts.size(); ++at) {
    const std::uint32_t word = conjuncts[at];
    build_cone(word >> 1U);
    const std::optional<unsigned int> unspent = room();
    DdNode* joined = fits[word >> 1U] ? conjoin(whole, read(word)) : nullptr;
    std::int64_t joined_size = 0;
    if (joined != nullptr) {
      const auto share = static_cast<std::int64_t>(
          unspent.value_or(0) / (conjuncts.size() - at));
      joined_size = Cudd_DagSize(joined);
      if (joined_size - whole_size >
          std::max<std::int64_t>(Cudd_DagSize(read(word)), share)) {
        Cudd_RecursiveDeref(dd, joined);
        joined = nullptr;
      }
    }
    release(word);
    if (joined == nullptr) {
      exact = false;
      continue;
    }
    Cudd_RecursiveDeref(dd, whole);
    whole = joined;
    whole_size = joined_size;
  }

  // The other inputs summed out: true wherever some value of them makes the
  // condition true. What is left decides drawn bits alone, each at its level
  // among them. Where summing them out passes the budget, every value of the
  // drawn bits is held.
  std::vector<int> others;
  std::vector<std::uint32_t> level_of(variables, 0);
  std::uint32_t levels = 0;
  for (std::uint32_t v = 0; v < variables; ++v) {
    if (condition.drawn[v]) {
      level_of[v] = levels++;
    } else {
      others.push_back(static_cast<int>(v));
    }
  }
  DdNode* projected = nullptr;
  DdNode* const cube =
      Cudd_IndicesToCube(dd, others.data(), static_cast<int>(others.size()));
  if (cube != nullptr) {
    Cudd_Ref(cube);
    const std::optional<unsigned int> limit = room();
    projected = limit.has_value()
                    ? Cudd_bddExistAbstractLimit(dd, whole, cube, *limit)
                    : nullptr;
    Cudd_RecursiveDeref(dd, cube);
  }
  Cudd_RecursiveDeref(dd, whole);
  if (projected == nullptr) {
    CheckStoppedAtLimit(dd);
    Cudd_ClearErrorCode(dd);
    exact = false;
    projected = Cudd_ReadOne(dd);
  }
  Cudd_Ref(projected);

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
  Cudd_RecursiveDeref(dd, projected);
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
  Natural rank = Natural::DrawBelow(rng, counts_[root_].ShiftedLeft(above));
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

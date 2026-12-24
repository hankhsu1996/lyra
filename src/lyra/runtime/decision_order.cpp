#include "lyra/runtime/decision_order.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <numeric>
#include <optional>
#include <queue>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"

namespace lyra::runtime {

namespace {

// What each of some conjuncts reads.
struct ConjunctReads {
  // The inputs of each, by their positions among the circuit's, in the order a
  // walk from it, the deeper of a gate's two inputs first, reaches them.
  std::vector<std::vector<std::uint32_t>> reads;
  // How far each lies above the inputs, the longest way down.
  std::vector<std::uint32_t> depth;
};

auto ReadsOf(
    const ConstraintCircuit& circuit, std::span<const CircuitLiteral> literals)
    -> ConjunctReads {
  const std::vector<std::uint32_t> depth = circuit.Depths();
  ConjunctReads out;
  out.reads.resize(literals.size());
  out.depth.reserve(literals.size());
  std::vector<std::size_t> walked_for(circuit.NodeCount(), literals.size());
  std::vector<std::uint32_t> walk;
  for (std::size_t c = 0; c < literals.size(); ++c) {
    out.depth.push_back(depth[literals[c].Node()]);
    walk.push_back(literals[c].Node());
    while (!walk.empty()) {
      const std::uint32_t node = walk.back();
      walk.pop_back();
      if (node == 0 || walked_for[node] == c) {
        continue;
      }
      walked_for[node] = c;
      if (circuit.IsInput(node)) {
        out.reads[c].push_back(circuit.InputIndex(node));
        continue;
      }
      const auto [left, right] = circuit.FaninOf(node);
      const bool right_is_deeper = depth[right.Node()] > depth[left.Node()];
      walk.push_back(right_is_deeper ? left.Node() : right.Node());
      walk.push_back(right_is_deeper ? right.Node() : left.Node());
    }
  }
  return out;
}

// The conjuncts in the order they are taken: next always the one `rank` puts
// lowest, the first listed of those it ranks alike. `rank` is given a conjunct
// and how many of the inputs it reads some conjunct taken reads.
template <typename Rank>
auto TakenInTurn(
    const ConjunctReads& conjuncts, std::uint32_t input_count, Rank rank)
    -> std::vector<std::size_t> {
  struct Queued {
    decltype(rank(std::size_t{0}, std::size_t{0})) key;
    std::size_t conjunct;
    std::size_t met;

    auto operator<=>(const Queued&) const = default;
  };
  // A conjunct is queued again each time more of its inputs are met, and an
  // entry its count has moved past is passed over.
  std::priority_queue<Queued, std::vector<Queued>, std::greater<>> queue;
  const auto enqueue = [&](std::size_t conjunct, std::size_t met) {
    queue.push(
        Queued{.key = rank(conjunct, met), .conjunct = conjunct, .met = met});
  };
  // The conjuncts reading each input none taken reads.
  std::vector<std::vector<std::size_t>> readers(input_count);
  for (std::size_t c = 0; c < conjuncts.reads.size(); ++c) {
    enqueue(c, 0);
    for (const std::uint32_t input : conjuncts.reads[c]) {
      readers[input].push_back(c);
    }
  }
  std::vector<std::size_t> met(conjuncts.reads.size(), 0);
  std::vector<bool> taken(conjuncts.reads.size(), false);
  std::vector<std::size_t> order;
  order.reserve(conjuncts.reads.size());
  while (!queue.empty()) {
    const Queued next = queue.top();
    queue.pop();
    if (taken[next.conjunct] || next.met != met[next.conjunct]) {
      continue;
    }
    taken[next.conjunct] = true;
    order.push_back(next.conjunct);
    for (const std::uint32_t input : conjuncts.reads[next.conjunct]) {
      for (const std::size_t c : std::exchange(readers[input], {})) {
        ++met[c];
        if (!taken[c]) {
          enqueue(c, met[c]);
        }
      }
    }
  }
  return order;
}

auto FewestUnmetFirst(const ConjunctReads& conjuncts, std::uint32_t input_count)
    -> std::vector<std::size_t> {
  return TakenInTurn(
      conjuncts, input_count, [&](std::size_t conjunct, std::size_t met) {
        return conjuncts.reads[conjunct].size() - met;
      });
}

// Of conjuncts with as large a share, the deepest is first.
auto LargestShareMetFirst(
    const ConjunctReads& conjuncts, std::uint32_t input_count)
    -> std::vector<std::size_t> {
  return TakenInTurn(
      conjuncts, input_count, [&](std::size_t conjunct, std::size_t met) {
        const std::size_t read =
            std::max<std::size_t>(conjuncts.reads[conjunct].size(), 1);
        return std::pair{
            static_cast<double>(read - met) / static_cast<double>(read),
            -std::int64_t{conjuncts.depth[conjunct]}};
      });
}

// The inputs the conjuncts read, each conjunct in the order `taken` placing
// those no conjunct before it read beside the input its walk reaches nearest
// them that is already placed: after the one it reached just before them, or
// where it reached none before, ahead of the first it reaches after; only a
// conjunct that reads nothing placed adds its inputs at the end. A value and
// the sum it equals then stand bit by bit beside the sum's operands however
// deep its carries run.
auto Interleaved(
    const ConjunctReads& conjuncts, std::uint32_t input_count,
    std::span<const std::size_t> taken) -> std::vector<std::uint32_t> {
  constexpr std::uint32_t kNone = ~std::uint32_t{0};
  std::vector<std::uint32_t> after(input_count, kNone);
  std::vector<std::uint32_t> before(input_count, kNone);
  std::uint32_t first_input = kNone;
  std::uint32_t last_input = kNone;
  const auto link = [&](std::uint32_t input, std::uint32_t previous,
                        std::uint32_t next) {
    before[input] = previous;
    after[input] = next;
    (previous == kNone ? first_input : after[previous]) = input;
    (next == kNone ? last_input : before[next]) = input;
  };
  std::vector<bool> placed(input_count, false);
  std::vector<std::uint32_t> leading;
  for (const std::size_t c : taken) {
    std::uint32_t previous = kNone;
    for (const std::uint32_t input : conjuncts.reads[c]) {
      if (placed[input]) {
        for (const std::uint32_t lead : leading) {
          link(lead, before[input], input);
        }
        leading.clear();
        previous = input;
        continue;
      }
      placed[input] = true;
      if (previous == kNone) {
        leading.push_back(input);
      } else {
        link(input, previous, after[previous]);
        previous = input;
      }
    }
    for (const std::uint32_t lead : leading) {
      link(lead, last_input, kNone);
    }
    leading.clear();
  }
  std::vector<std::uint32_t> order;
  for (std::uint32_t input = first_input; input != kNone;
       input = after[input]) {
    order.push_back(input);
  }
  return order;
}

// The nodes some conjuncts read, the constant left out, numbered anew with
// every gate after the nodes it reads. A gate joining conjuncts is none of
// them, since a diagram holds nothing for it.
struct Network {
  struct Gate {
    std::uint32_t node;
    std::uint32_t left;
    std::uint32_t right;
  };
  // The input each node is, or none for a gate.
  std::vector<std::optional<std::uint32_t>> input;
  std::vector<Gate> gates;
};

auto NetworkOf(
    const ConstraintCircuit& circuit, std::span<const CircuitLiteral> conjuncts)
    -> Network {
  std::vector<bool> is_read(circuit.NodeCount(), false);
  for (const CircuitLiteral conjunct : conjuncts) {
    is_read[conjunct.Node()] = true;
  }
  for (std::uint32_t node = circuit.NodeCount() - 1; node > 0; --node) {
    if (is_read[node] && !circuit.IsInput(node)) {
      const auto [left, right] = circuit.FaninOf(node);
      is_read[left.Node()] = true;
      is_read[right.Node()] = true;
    }
  }
  Network network;
  std::vector<std::uint32_t> number(circuit.NodeCount(), 0);
  for (std::uint32_t node = 1; node < circuit.NodeCount(); ++node) {
    if (!is_read[node]) {
      continue;
    }
    number[node] = static_cast<std::uint32_t>(network.input.size());
    if (circuit.IsInput(node)) {
      network.input.emplace_back(circuit.InputIndex(node));
      continue;
    }
    network.input.emplace_back(std::nullopt);
    const auto [left, right] = circuit.FaninOf(node);
    network.gates.push_back(
        {.node = number[node],
         .left = number[left.Node()],
         .right = number[right.Node()]});
  }
  return network;
}

// Where each node of `network` is known, its inputs decided in `order`: an
// input at its own place, and a gate at the last of what it reads.
auto KnownAt(
    const Network& network, std::uint32_t input_count,
    std::span<const std::uint32_t> order) -> std::vector<std::uint32_t> {
  std::vector<std::uint32_t> place(input_count, 0);
  for (std::uint32_t at = 0; at < order.size(); ++at) {
    place[order[at]] = at;
  }
  std::vector<std::uint32_t> known;
  known.reserve(network.input.size());
  for (const std::optional<std::uint32_t>& input : network.input) {
    known.push_back(input.has_value() ? place[*input] : 0);
  }
  for (const auto& [node, left, right] : network.gates) {
    known[node] = std::max(known[left], known[right]);
  }
  return known;
}

// How many nodes are read across the places of an order.
struct Crossings {
  std::uint32_t widest = 0;
  std::uint64_t total = 0;

  auto operator<=>(const Crossings&) const = default;
};

auto CrossingsOf(
    const Network& network, std::uint32_t input_count,
    std::span<const std::uint32_t> order) -> Crossings {
  const std::vector<std::uint32_t> known = KnownAt(network, input_count, order);
  std::vector<std::uint32_t> last_read = known;
  for (const auto& [node, left, right] : network.gates) {
    last_read[left] = std::max(last_read[left], known[node]);
    last_read[right] = std::max(last_read[right], known[node]);
  }
  std::vector<std::uint32_t> opened(order.size(), 0);
  std::vector<std::uint32_t> closed(order.size(), 0);
  for (std::size_t node = 0; node < known.size(); ++node) {
    ++opened[known[node]];
    ++closed[last_read[node]];
  }
  Crossings out;
  std::uint32_t open = 0;
  for (std::size_t at = 0; at < order.size(); ++at) {
    open += opened[at];
    open -= closed[at];
    out.widest = std::max(out.widest, open);
    out.total += open;
  }
  return out;
}

// A point on a line of nodes: a place in it, and how far on toward the next, in
// parts of which there are as many as the line has places.
struct Destination {
  std::uint32_t place;
  std::uint32_t part;
};

// The nodes of `line` from the least destination to the greatest, those of one
// destination kept in the order they stand. Both fields are below the line's
// size, so counting by the part and then by the place sorts in steps that
// follow that size alone.
auto SortedByDestination(
    std::span<const std::uint32_t> line, std::span<const Destination> toward)
    -> std::vector<std::uint32_t> {
  const auto sorted_by = [&](std::span<const std::uint32_t> nodes,
                             std::uint32_t Destination::* field) {
    std::vector<std::uint32_t> starts(nodes.size() + 1, 0);
    for (const std::uint32_t node : nodes) {
      ++starts[toward[node].*field + 1];
    }
    std::partial_sum(starts.begin(), starts.end(), starts.begin());
    std::vector<std::uint32_t> sorted(nodes.size());
    for (const std::uint32_t node : nodes) {
      sorted[starts[toward[node].*field]++] = node;
    }
    return sorted;
  };
  return sorted_by(sorted_by(line, &Destination::part), &Destination::place);
}

// `order` with the inputs moved toward what reads them: every node of the
// network laid in one line, each gate drawn toward the middle of itself and
// what it reads and each node toward the middle of the gates it is in, while
// that brings what reads each other closer.
auto PulledTogether(
    const Network& network, std::uint32_t input_count,
    std::span<const std::uint32_t> order) -> std::vector<std::uint32_t> {
  const std::vector<std::uint32_t> known = KnownAt(network, input_count, order);
  std::vector<std::uint32_t> line(known.size());
  std::ranges::iota(line, 0U);
  std::ranges::stable_sort(
      line, {}, [&](std::uint32_t node) { return known[node]; });
  const auto places_of = [](std::span<const std::uint32_t> nodes) {
    std::vector<std::uint32_t> place(nodes.size());
    for (std::uint32_t at = 0; at < nodes.size(); ++at) {
      place[nodes[at]] = at;
    }
    return place;
  };
  const auto span_of = [&](std::span<const std::uint32_t> place) {
    std::uint64_t span = 0;
    for (const auto& [node, left, right] : network.gates) {
      const auto [low, high] =
          std::minmax({place[node], place[left], place[right]});
      span += high - low;
    }
    return span;
  };
  std::vector<std::uint32_t> place = places_of(line);
  std::uint64_t span = span_of(place);
  // As many rounds as the logarithm of the network's size, a few times over.
  const int rounds = 4 * std::bit_width(line.size());
  for (int round = 0; round < rounds; ++round) {
    // Three times the middle of each gate, summed for each node it is of.
    std::vector<std::uint64_t> pull(line.size(), 0);
    std::vector<std::uint32_t> pulls(line.size(), 0);
    for (const auto& [node, left, right] : network.gates) {
      const std::uint64_t middle =
          std::uint64_t{place[node]} + place[left] + place[right];
      for (const std::uint32_t of : {node, left, right}) {
        pull[of] += middle;
        ++pulls[of];
      }
    }
    std::vector<Destination> toward(line.size());
    for (std::size_t node = 0; node < line.size(); ++node) {
      if (pulls[node] == 0) {
        toward[node] = {.place = place[node], .part = 0};
        continue;
      }
      const std::uint64_t whole = 3 * std::uint64_t{pulls[node]};
      toward[node] = {
          .place = static_cast<std::uint32_t>(pull[node] / whole),
          .part = static_cast<std::uint32_t>(
              pull[node] % whole * line.size() / whole)};
    }
    std::vector<std::uint32_t> moved = SortedByDestination(line, toward);
    std::vector<std::uint32_t> moved_place = places_of(moved);
    const std::uint64_t moved_span = span_of(moved_place);
    if (moved_span >= span) {
      break;
    }
    line = std::move(moved);
    place = std::move(moved_place);
    span = moved_span;
  }
  std::vector<std::uint32_t> out;
  out.reserve(order.size());
  for (const std::uint32_t node : line) {
    if (network.input[node].has_value()) {
      out.push_back(*network.input[node]);
    }
  }
  return out;
}

}  // namespace

auto ScheduleOf(
    const ConstraintCircuit& circuit, std::span<const CircuitLiteral> conjuncts)
    -> std::vector<CircuitLiteral> {
  std::vector<CircuitLiteral> schedule;
  schedule.reserve(conjuncts.size());
  for (const std::size_t c :
       FewestUnmetFirst(ReadsOf(circuit, conjuncts), circuit.InputCount())) {
    schedule.push_back(conjuncts[c]);
  }
  return schedule;
}

auto DecisionOrderOf(const ConstraintCircuit& circuit, CircuitLiteral condition)
    -> std::vector<std::uint32_t> {
  const std::vector<CircuitLiteral> conjuncts = circuit.ConjunctsOf(condition);
  const std::uint32_t input_count = circuit.InputCount();
  const ConjunctReads reads = ReadsOf(circuit, conjuncts);
  const Network network = NetworkOf(circuit, conjuncts);
  std::optional<Crossings> fewest;
  std::vector<std::uint32_t> best;
  const auto consider = [&](std::span<const std::size_t> taken) {
    // The walks say nothing of which end comes first, and the count tells the
    // ends apart: a gate is known only at the last of what it reads, so a run
    // of carries laid out from its far end is read across all of its length.
    std::vector<std::uint32_t> walked = Interleaved(reads, input_count, taken);
    std::vector<std::uint32_t> turned(walked.rbegin(), walked.rend());
    if (CrossingsOf(network, input_count, turned) <
        CrossingsOf(network, input_count, walked)) {
      walked = std::move(turned);
    }
    std::vector<std::uint32_t> order =
        PulledTogether(network, input_count, walked);
    const Crossings crossings = CrossingsOf(network, input_count, order);
    if (!fewest.has_value() || crossings < *fewest) {
      fewest = crossings;
      best = std::move(order);
    }
  };
  consider(FewestUnmetFirst(reads, input_count));
  consider(LargestShareMetFirst(reads, input_count));
  return best;
}

}  // namespace lyra::runtime

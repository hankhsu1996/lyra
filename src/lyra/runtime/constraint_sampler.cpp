#include "lyra/runtime/constraint_sampler.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <list>
#include <memory>
#include <mutex>
#include <optional>
#include <span>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/runtime/constraint_bdd.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/constraint_sat.hpp"
#include "lyra/runtime/decision_order.hpp"
#include "lyra/runtime/independent_draw.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_work.hpp"

namespace lyra::runtime {

namespace {

// How many values of a condition's drawn bits are listed, where its diagram
// leaves some conjunct out, before it is drawn from by checking draws instead.
constexpr std::size_t kMostAnswersListed = 1024;

// How many draws from a diagram that leaves some conjunct out are checked
// before the call stops, none of them having made the whole condition true:
// where one draw in a thousand makes it true, a call stops about once in
// e^65.
constexpr int kMostDrawsChecked = 1 << 16U;

// How many bytes the distributions kept and the conditions keying them hold
// together, past which the one drawn from longest ago is let go.
constexpr std::size_t kKeptBytes = std::size_t{64} << 20U;

// Every value the condition makes true, as a diagram of them.
struct DiagramOfAnswers {
  ConstraintBdd diagram;
};
// Every value of the drawn bits the condition reads that it makes true,
// listed. Those bits are the first levels, since a condition numbers the inputs
// it reads before the others; a drawn bit after them takes either value.
struct ListOfAnswers {
  std::uint32_t levels;
  std::vector<std::vector<bool>> answers;
};
// A diagram holding every value the condition makes true and others besides,
// each value drawn from it kept only where the whole condition holds.
struct DiagramCoveringAnswers {
  ConstraintBdd diagram;
};
using Answers =
    std::variant<DiagramOfAnswers, ListOfAnswers, DiagramCoveringAnswers>;

// How a condition's drawn bits are drawn uniformly: some of them from
// `answers`, and the rest computed from those.
struct Distribution {
  // Which bits those are, and each of the condition's drawn bits, in the order
  // of its inputs, as what they make it.
  IndependentDraw draw;
  // Where each input left to draw lies among the levels of the answers.
  std::vector<std::uint32_t> level_of_input;
  Answers answers;
};

auto HeldBytes(const Distribution& distribution) -> std::size_t {
  const IndependentDraw& draw = distribution.draw;
  const std::size_t words = draw.order.size() + draw.inputs.size() +
                            draw.asked.size() +
                            distribution.level_of_input.size();
  return draw.circuit.HeldBytes() + (words * sizeof(std::uint32_t)) +
         std::visit(
             Overloaded{
                 [](const DiagramOfAnswers& of) {
                   return of.diagram.HeldBytes();
                 },
                 [](const ListOfAnswers& of) {
                   std::size_t bytes = 0;
                   for (const std::vector<bool>& answer : of.answers) {
                     bytes += (answer.size() / 8) + sizeof(std::vector<bool>);
                   }
                   return bytes;
                 },
                 [](const DiagramCoveringAnswers& of) {
                   return of.diagram.HeldBytes();
                 }},
             distribution.answers);
}

auto DiagramOf(const NumberedCondition& condition, std::size_t node_budget)
    -> ConstraintBdd {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().Randomizing().diagrams_built;
  }
  return ConstraintBdd::Build(condition, node_budget);
}

// Every value `condition` makes true listed, or none where there are many.
auto ListedAnswersOf(const NumberedCondition& condition)
    -> std::optional<ListOfAnswers> {
  ConstraintCircuit circuit;
  const CircuitLiteral instantiated = Instantiate(condition, circuit);
  std::vector<std::uint32_t> read_drawn;
  for (std::uint32_t v = 0; v < condition.read; ++v) {
    if (condition.drawn[v]) {
      read_drawn.push_back(v);
    }
  }
  ConstraintSat sat(circuit);
  sat.Require(instantiated);
  std::optional<std::vector<std::vector<bool>>> answers =
      std::move(sat).Answers(read_drawn, kMostAnswersListed);
  if (!answers.has_value()) {
    return std::nullopt;
  }
  return ListOfAnswers{
      .levels =
          static_cast<std::uint32_t>(std::ranges::count(condition.drawn, true)),
      .answers = *std::move(answers)};
}

// How `condition` is drawn from: by the diagram of what computing leaves of it
// where that is exact; else by every value of that listed where there are few;
// else by checking draws from a diagram that covers them.
auto DistributionOf(const NumberedCondition& condition, std::size_t node_budget)
    -> Distribution {
  ConstraintCircuit circuit;
  const CircuitLiteral instantiated = Instantiate(condition, circuit);
  std::vector<std::uint32_t> drawn;
  for (std::uint32_t v = 0; v < condition.drawn.size(); ++v) {
    if (condition.drawn[v]) {
      drawn.push_back(v);
    }
  }
  // Taken from the condition as it was stated: with an input computed, a part
  // that read it reads everything it is computed from, and which inputs the
  // parts tie closely no longer shows.
  std::vector<std::uint32_t> order = DecisionOrderOf(circuit, instantiated);
  IndependentDraw left = IndependentDrawOf(circuit, instantiated, drawn, order);
  NumberedDraw left_numbered = ScheduledConditionOf(
      left.circuit, left.condition, left.inputs, left.order);
  ConstraintBdd left_diagram = DiagramOf(left_numbered.condition, node_budget);
  if (left_diagram.Exact() || left_diagram.Empty()) {
    return {
        .draw = std::move(left),
        .level_of_input = std::move(left_numbered.level_of_drawn),
        .answers = DiagramOfAnswers{.diagram = std::move(left_diagram)}};
  }
  if (auto listed = ListedAnswersOf(left_numbered.condition)) {
    return {
        .draw = std::move(left),
        .level_of_input = std::move(left_numbered.level_of_drawn),
        .answers = *std::move(listed)};
  }
  return {
      .draw = std::move(left),
      .level_of_input = std::move(left_numbered.level_of_drawn),
      .answers = DiagramCoveringAnswers{.diagram = std::move(left_diagram)}};
}

struct DistributionKey {
  NumberedCondition condition;
  std::size_t node_budget;

  auto operator==(const DistributionKey&) const -> bool = default;
};

struct DistributionKeyHash {
  auto operator()(const DistributionKey& key) const -> std::size_t {
    std::size_t seed = NumberedCondition::Hash{}(key.condition);
    base::HashCombine(seed, key.node_budget);
    return seed;
  }
};

// The distributions built so far, by the condition they draw from, kept for
// the next draw of the same condition. Whether one is kept never changes what
// a draw returns, since building it again gives the same distribution.
class DistributionStore {
 public:
  auto FindOrBuild(const DistributionKey& key)
      -> std::shared_ptr<const Distribution> {
    {
      const std::scoped_lock lock(mutex_);
      if (const auto it = entries_.find(key); it != entries_.end()) {
        recency_.splice(recency_.begin(), recency_, it->second.recency);
        return it->second.distribution;
      }
    }
    auto distribution = std::make_shared<const Distribution>(
        DistributionOf(key.condition, key.node_budget));
    const std::scoped_lock lock(mutex_);
    if (const auto it = entries_.find(key); it != entries_.end()) {
      return it->second.distribution;
    }
    const std::size_t bytes =
        ((key.condition.words.size() + key.condition.conjuncts.size()) *
         sizeof(std::uint32_t)) +
        HeldBytes(*distribution);
    const auto kept = entries_
                          .emplace(
                              key,
                              Entry{
                                  .distribution = distribution,
                                  .bytes = bytes,
                                  .recency = {}})
                          .first;
    recency_.push_front(&kept->first);
    kept->second.recency = recency_.begin();
    kept_ += bytes;
    while (kept_ > kKeptBytes && recency_.size() > 1) {
      const auto oldest = entries_.find(*recency_.back());
      kept_ -= oldest->second.bytes;
      recency_.pop_back();
      entries_.erase(oldest);
    }
    return distribution;
  }

 private:
  struct Entry {
    std::shared_ptr<const Distribution> distribution;
    std::size_t bytes;
    std::list<const DistributionKey*>::iterator recency;
  };

  std::mutex mutex_;
  std::unordered_map<DistributionKey, Entry, DistributionKeyHash> entries_;
  // The keys of `entries_`, the one drawn from last first.
  std::list<const DistributionKey*> recency_;
  std::size_t kept_ = 0;
};

auto Distributions() -> DistributionStore& {
  static DistributionStore& store = *new DistributionStore();
  return store;
}

}  // namespace

ConstraintSampler::ConstraintSampler(
    const ConstraintCircuit& circuit, std::size_t node_budget)
    : circuit_(&circuit), node_budget_(node_budget) {
}

auto ConstraintSampler::Draw(
    CircuitLiteral condition, std::span<const std::uint32_t> inputs,
    DrawRng& rng) const -> std::optional<std::vector<bool>> {
  if (condition == kFalseLiteral) {
    return std::nullopt;
  }
  NumberedDraw numbered = CanonicalConditionOf(*circuit_, condition, inputs);
  const std::shared_ptr<const Distribution> distribution =
      Distributions().FindOrBuild(
          DistributionKey{
              .condition = std::move(numbered.condition),
              .node_budget = node_budget_});
  const IndependentDraw& draw = distribution->draw;
  const std::vector<std::uint32_t>& level_of_input =
      distribution->level_of_input;
  // The value of each input asked for where the levels of the answers are
  // decided so, those not drawn computed from those that are.
  const auto asked_where = [&](const std::vector<bool>& decided) {
    std::vector<bool> value(draw.circuit.InputCount(), false);
    for (std::size_t i = 0; i < draw.inputs.size(); ++i) {
      value[draw.inputs[i]] = decided[level_of_input[i]];
    }
    const std::vector<bool> asked = draw.circuit.Evaluate(draw.asked, value);
    std::vector<bool> out;
    out.reserve(inputs.size());
    for (const std::uint32_t level : numbered.level_of_drawn) {
      out.push_back(asked[level]);
    }
    return out;
  };
  return std::visit(
      Overloaded{
          [&](const DiagramOfAnswers& of) -> std::optional<std::vector<bool>> {
            if (of.diagram.Empty()) {
              return std::nullopt;
            }
            return asked_where(of.diagram.Draw(rng));
          },
          [&](const ListOfAnswers& of) -> std::optional<std::vector<bool>> {
            if (of.answers.empty()) {
              return std::nullopt;
            }
            const std::vector<bool>& answer =
                of.answers[DrawBelow(rng, of.answers.size())];
            std::vector<bool> decided(answer);
            decided.resize(of.levels);
            for (std::size_t level = answer.size(); level < of.levels;
                 ++level) {
              decided[level] = DrawBelow(rng, 2) != 0;
            }
            return asked_where(decided);
          },
          [&](const DiagramCoveringAnswers& of)
              -> std::optional<std::vector<bool>> {
            ConstraintSat sat(draw.circuit);
            sat.Require(draw.condition);
            std::vector<CircuitLiteral> drawn_bits(draw.inputs.size());
            for (int drawn = 0; drawn < kMostDrawsChecked; ++drawn) {
              const std::vector<bool> decided = of.diagram.Draw(rng);
              for (std::size_t i = 0; i < draw.inputs.size(); ++i) {
                const CircuitLiteral input =
                    CircuitLiteral::Of(draw.circuit.InputNode(draw.inputs[i]));
                drawn_bits[i] =
                    decided[level_of_input[i]] ? input : input.Negated();
              }
              if (sat.Satisfiable(drawn_bits)) {
                return asked_where(decided);
              }
            }
            throw SimulationError::LimitOfTheTool(
                "'randomize' cannot draw uniformly among the values its "
                "constraints allow within '+{}{}'",
                RandomizeSettings::kNodeBudgetOption, node_budget_);
          }},
      distribution->answers);
}

auto ConstraintSampler::Count(
    CircuitLiteral condition, std::span<const std::uint32_t> inputs) const
    -> std::optional<Natural> {
  if (condition == kFalseLiteral) {
    return Natural{};
  }
  const std::shared_ptr<const Distribution> distribution =
      Distributions().FindOrBuild(
          DistributionKey{
              .condition =
                  CanonicalConditionOf(*circuit_, condition, inputs).condition,
              .node_budget = node_budget_});
  // Each answer of the inputs left to draw is one answer of those asked about,
  // the rest being computed from them.
  return std::visit(
      Overloaded{
          [](const DiagramOfAnswers& of) -> std::optional<Natural> {
            return of.diagram.Count();
          },
          [](const ListOfAnswers& of) -> std::optional<Natural> {
            if (of.answers.empty()) {
              return Natural{};
            }
            // Each bit the condition does not read takes either value.
            return Natural{of.answers.size()}.ShiftedLeft(
                of.levels -
                static_cast<std::uint32_t>(of.answers.front().size()));
          },
          [](const DiagramCoveringAnswers&) -> std::optional<Natural> {
            return std::nullopt;
          }},
      distribution->answers);
}

}  // namespace lyra::runtime

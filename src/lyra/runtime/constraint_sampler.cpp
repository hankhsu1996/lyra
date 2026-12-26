#include "lyra/runtime/constraint_sampler.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <map>
#include <memory>
#include <numeric>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_bdd.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/constraint_sat.hpp"
#include "lyra/runtime/decision_order.hpp"
#include "lyra/runtime/equivalence_classes.hpp"
#include "lyra/runtime/independent_draw.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_work.hpp"

namespace lyra::runtime {

namespace {

// How many values of a condition's drawn bits are listed, where its diagram
// leaves some conjunct out, before it is drawn from by checking draws instead.
constexpr std::size_t kMostAnswersListed = 1024;
// One part in how many of the work planned finding them after the first may
// take, and finding the first draw that is kept, where draws are checked. A
// list costs a search for each value and a draw next to nothing, and both are
// tried only after a diagram was.
constexpr std::size_t kShareToList = 8;
constexpr std::size_t kShareToOneKept = 16;

// How many of the bits a diagram draws take as long as one visit of a term.
constexpr std::size_t kDrawnBitsToAVisit = 4;

// Every value the condition makes true, as a diagram of them, and the level of
// each input drawn.
struct DiagramOfAnswers {
  ConstraintBdd diagram;
  std::vector<std::uint32_t> level_of_input;
};
// Every value the condition makes true, listed, in the inputs' order.
struct ListOfAnswers {
  std::vector<std::vector<bool>> answers;
};
// A diagram holding every value the condition makes true and others besides,
// each value drawn from it kept only where the whole condition holds.
struct DiagramCoveringAnswers {
  ConstraintBdd diagram;
  std::vector<std::uint32_t> level_of_input;
  // The condition as the inputs drawn give it, none where it reads others, so
  // that whether some value of those completes a draw takes a search.
  std::optional<CircuitFunction> condition;
};
// Some of the inputs drawn, by their places among them, with what the condition
// asks of them, which asks nothing of the others.
struct PartOfAnswers {
  ConstraintSampler sampler;
  std::vector<std::size_t> places;
};
struct AnswersInParts {
  std::vector<PartOfAnswers> parts;
};
using Answers = std::variant<
    DiagramOfAnswers, ListOfAnswers, DiagramCoveringAnswers, AnswersInParts>;

// The conjuncts of a condition that read some input in common, directly or
// through others, and the places of the drawn inputs they read.
struct TiedConjuncts {
  CircuitLiteral condition = kTrueLiteral;
  std::vector<std::uint32_t> inputs;
  std::vector<std::size_t> places;
};

// `draw`'s condition as conditions no two of which read an input in common, the
// drawn inputs it does not read being one more.
auto Split(IndependentDraw& draw) -> std::vector<TiedConjuncts> {
  const std::vector<CircuitLiteral> conjuncts =
      draw.circuit.ConjunctsOf(draw.condition);
  // A gate is tied to what it reads, so conjuncts meeting at one are tied to
  // each other, and each node is walked from once.
  const std::uint32_t nodes = draw.circuit.NodeCount();
  EquivalenceClasses tied(nodes);
  std::vector<bool> is_read(nodes, false);
  std::vector<std::uint32_t> walk;
  walk.reserve(conjuncts.size());
  for (const CircuitLiteral conjunct : conjuncts) {
    walk.push_back(conjunct.Node());
  }
  while (!walk.empty()) {
    const std::uint32_t node = walk.back();
    walk.pop_back();
    if (is_read[node] || CircuitLiteral::Of(node).IsConstant()) {
      continue;
    }
    is_read[node] = true;
    if (!draw.circuit.IsInput(node)) {
      const auto [left, right] = draw.circuit.FaninOf(node);
      for (const std::uint32_t read : {left.Node(), right.Node()}) {
        tied.Join(node, read);
        walk.push_back(read);
      }
    }
  }
  // The part a node is in, none for one no conjunct reads.
  const auto part_of = [&](std::uint32_t node) -> std::optional<std::uint32_t> {
    if (!is_read[node]) {
      return std::nullopt;
    }
    return tied.LeaderOf(node);
  };
  std::map<std::optional<std::uint32_t>, TiedConjuncts> parts;
  for (const CircuitLiteral conjunct : conjuncts) {
    TiedConjuncts& part = parts[part_of(conjunct.Node())];
    part.condition = draw.circuit.And(part.condition, conjunct);
  }
  for (std::size_t place = 0; place < draw.inputs.size(); ++place) {
    const std::uint32_t input = draw.inputs[place];
    TiedConjuncts& part = parts[part_of(draw.circuit.InputNode(input))];
    part.inputs.push_back(input);
    part.places.push_back(place);
  }
  std::vector<TiedConjuncts> out;
  out.reserve(parts.size());
  for (auto& [leader, part] : parts) {
    out.push_back(std::move(part));
  }
  return out;
}

auto ReducedDrawOf(
    const ConstraintCircuit& circuit, CircuitLiteral condition,
    std::span<const std::uint32_t> inputs, RandomizeWork& work)
    -> IndependentDraw {
  // It is made again of what is left of it.
  work.Spend(circuit.CostOfMaking());
  // Taken from the condition as it was stated: with an input computed, a part
  // that read it reads everything it is computed from, and which inputs the
  // parts tie closely no longer shows.
  const std::vector<std::uint32_t> order = DecisionOrderOf(circuit, condition);
  return IndependentDrawOf(circuit, condition, inputs, order);
}

void NoteDiagramBuilt() {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().Randomizing().diagrams_built;
  }
}

// The bit of every input of the circuit where those `draw` draws hold `held`.
auto InputsWhere(const IndependentDraw& draw, const std::vector<bool>& held)
    -> std::vector<bool> {
  std::vector<bool> inputs(draw.circuit.InputCount(), false);
  for (std::size_t i = 0; i < draw.inputs.size(); ++i) {
    inputs[draw.inputs[i]] = held[i];
  }
  return inputs;
}

// The same as what each input drawn is required to be.
auto LiteralsWhere(const IndependentDraw& draw, const std::vector<bool>& held)
    -> std::vector<CircuitLiteral> {
  std::vector<CircuitLiteral> literals;
  literals.reserve(held.size());
  for (std::size_t i = 0; i < draw.inputs.size(); ++i) {
    const CircuitLiteral input =
        CircuitLiteral::Of(draw.circuit.InputNode(draw.inputs[i]));
    literals.push_back(held[i] ? input : input.Negated());
  }
  return literals;
}

// A draw from `diagram`, each input's bit in the inputs' order.
auto DrawnFrom(
    const ConstraintBdd& diagram, std::span<const std::uint32_t> level_of_input,
    DrawRng& rng) -> std::vector<bool> {
  const std::vector<bool> decided = diagram.Draw(rng);
  std::vector<bool> bits;
  bits.reserve(level_of_input.size());
  for (const std::uint32_t level : level_of_input) {
    bits.push_back(decided[level]);
  }
  return bits;
}

// The first draw from what covers the answers of `draw` that is one of them;
// none where finding one takes more than `most_work`.
auto FirstKept(
    const IndependentDraw& draw, const DiagramCoveringAnswers& of,
    std::size_t most_work, DrawRng& rng, RandomizeWork& work)
    -> std::optional<std::vector<bool>> {
  const auto first_where =
      [&](const auto& holds) -> std::optional<std::vector<bool>> {
    const std::size_t begun = work.Spent();
    while (work.Spent() - begun <= most_work) {
      work.Spend(1 + (draw.inputs.size() / kDrawnBitsToAVisit));
      std::vector<bool> bits = DrawnFrom(of.diagram, of.level_of_input, rng);
      if (holds(bits)) {
        return bits;
      }
    }
    return std::nullopt;
  };
  if (of.condition.has_value()) {
    return first_where([&](const std::vector<bool>& bits) -> bool {
      work.Spend(of.condition->CostOfOnce());
      return of.condition->At(InputsWhere(draw, bits)).front();
    });
  }
  ConstraintSat sat(draw.circuit, work);
  sat.Require(draw.condition);
  return first_where([&](const std::vector<bool>& bits) {
    return sat.Satisfiable(LiteralsWhere(draw, bits));
  });
}

// How what `draw` leaves to draw is drawn: by its diagram where that is exact;
// else in parts where it falls into some; else by every value listed where
// there are few; else by checking draws from a diagram that covers them, where
// one is seen to be kept.
auto AnswersOf(
    IndependentDraw& draw, const QuestionBudget& budget, RandomizeWork& work)
    -> std::optional<Answers> {
  NumberedDraw numbered = ScheduledConditionOf(
      draw.circuit, draw.condition, draw.inputs, draw.order);
  NoteDiagramBuilt();
  ConstraintBdd diagram =
      ConstraintBdd::Build(numbered.condition, budget.nodes, work);
  if (diagram.Exact() || diagram.Empty()) {
    return DiagramOfAnswers{
        .diagram = std::move(diagram),
        .level_of_input = std::move(numbered.level_of_drawn)};
  }
  if (std::vector<TiedConjuncts> parts = Split(draw); parts.size() > 1) {
    AnswersInParts in_parts;
    in_parts.parts.reserve(parts.size());
    const QuestionBudget of_each{
        .nodes = budget.nodes, .work = budget.work / parts.size()};
    for (TiedConjuncts& part : parts) {
      auto sampler = ConstraintSampler::Of(
          draw.circuit, part.condition, part.inputs, of_each, work);
      if (!sampler.has_value()) {
        return std::nullopt;
      }
      in_parts.parts.push_back(
          {.sampler = *std::move(sampler), .places = std::move(part.places)});
    }
    return in_parts;
  }
  ConstraintSat sat(draw.circuit, work);
  sat.Require(draw.condition);
  if (auto listed = std::move(sat).Answers(
          draw.inputs, kMostAnswersListed, budget.work / kShareToList)) {
    return ListOfAnswers{.answers = *std::move(listed)};
  }
  std::optional<CircuitFunction> condition;
  if (!std::ranges::contains(numbered.condition.drawn, false)) {
    condition.emplace(draw.circuit, CircuitBits{draw.condition});
  }
  DiagramCoveringAnswers covering{
      .diagram = std::move(diagram),
      .level_of_input = std::move(numbered.level_of_drawn),
      .condition = std::move(condition)};
  // One draw kept within this is what says that later ones will be, so it is
  // made of a generator of its own: what is built follows from the condition.
  DrawRng rng{RandomSeed{1}};
  if (!FirstKept(draw, covering, budget.work / kShareToOneKept, rng, work)
           .has_value()) {
    return std::nullopt;
  }
  return covering;
}

}  // namespace

struct ConstraintSampler::Distribution {
  Distribution(IndependentDraw of, Answers its_answers)
      : draw(std::move(of)),
        asked(draw.circuit, draw.asked),
        answers(std::move(its_answers)) {
  }

  // Which inputs are drawn.
  IndependentDraw draw;
  // Each input asked for, as those drawn give it.
  CircuitFunction asked;
  Answers answers;
};

auto ConstraintSampler::Of(
    const ConstraintCircuit& circuit, CircuitLiteral condition,
    std::span<const std::uint32_t> inputs, const QuestionBudget& budget,
    RandomizeWork& work) -> std::optional<ConstraintSampler> {
  IndependentDraw draw = ReducedDrawOf(circuit, condition, inputs, work);
  std::optional<Answers> answers = AnswersOf(draw, budget, work);
  if (!answers.has_value()) {
    return std::nullopt;
  }
  return ConstraintSampler(
      std::make_unique<const Distribution>(
          std::move(draw), *std::move(answers)));
}

ConstraintSampler::ConstraintSampler(
    std::unique_ptr<const Distribution> distribution)
    : distribution_(std::move(distribution)) {
}

auto ConstraintSampler::OfOneDiagram(
    const ConstraintCircuit& circuit, CircuitLiteral condition,
    std::span<const std::uint32_t> inputs, std::size_t node_budget,
    RandomizeWork& work) -> std::optional<ConstraintSampler> {
  IndependentDraw draw = ReducedDrawOf(circuit, condition, inputs, work);
  NumberedDraw numbered = ScheduledConditionOf(
      draw.circuit, draw.condition, draw.inputs, draw.order);
  NoteDiagramBuilt();
  auto diagram =
      ConstraintBdd::BuildWhole(numbered.condition, node_budget, work);
  if (!diagram.has_value()) {
    return std::nullopt;
  }
  return ConstraintSampler(
      std::make_unique<const Distribution>(
          std::move(draw),
          DiagramOfAnswers{
              .diagram = *std::move(diagram),
              .level_of_input = std::move(numbered.level_of_drawn)}));
}

ConstraintSampler::ConstraintSampler(ConstraintSampler&&) noexcept = default;
auto ConstraintSampler::operator=(ConstraintSampler&&) noexcept
    -> ConstraintSampler& = default;
ConstraintSampler::~ConstraintSampler() = default;

auto ConstraintSampler::Draw(DrawRng& rng, RandomizeWork& work) const
    -> std::optional<std::vector<bool>> {
  const IndependentDraw& draw = distribution_->draw;
  const std::optional<std::vector<bool>> drawn = std::visit(
      Overloaded{
          [&](const DiagramOfAnswers& of) -> std::optional<std::vector<bool>> {
            if (of.diagram.Empty()) {
              return std::nullopt;
            }
            return DrawnFrom(of.diagram, of.level_of_input, rng);
          },
          [&](const ListOfAnswers& of) -> std::optional<std::vector<bool>> {
            if (of.answers.empty()) {
              return std::nullopt;
            }
            return of.answers[DrawBelow(rng, of.answers.size())];
          },
          [&](const DiagramCoveringAnswers& of)
              -> std::optional<std::vector<bool>> {
            return FirstKept(draw, of, work.Left(), rng, work);
          },
          [&](const AnswersInParts& of) -> std::optional<std::vector<bool>> {
            std::vector<bool> bits(draw.inputs.size(), false);
            for (const PartOfAnswers& part : of.parts) {
              const auto value = part.sampler.Draw(rng, work);
              if (!value.has_value()) {
                return std::nullopt;
              }
              for (std::size_t i = 0; i < part.places.size(); ++i) {
                bits[part.places[i]] = (*value)[i];
              }
            }
            return bits;
          }},
      distribution_->answers);
  if (!drawn.has_value()) {
    return std::nullopt;
  }
  return distribution_->asked.At(InputsWhere(draw, *drawn));
}

auto ConstraintSampler::Count() const -> std::optional<Natural> {
  // Each answer of the inputs left to draw is one answer of those asked about,
  // the rest being computed from them.
  return std::visit(
      Overloaded{
          [](const DiagramOfAnswers& of) -> std::optional<Natural> {
            return of.diagram.Count();
          },
          [](const ListOfAnswers& of) -> std::optional<Natural> {
            return Natural{of.answers.size()};
          },
          [](const DiagramCoveringAnswers&) -> std::optional<Natural> {
            return std::nullopt;
          },
          [](const AnswersInParts& of) -> std::optional<Natural> {
            Natural product{1};
            for (const PartOfAnswers& part : of.parts) {
              const std::optional<Natural> count = part.sampler.Count();
              if (!count.has_value()) {
                return std::nullopt;
              }
              product = product * *count;
            }
            return product;
          }},
      distribution_->answers);
}

auto ConstraintSampler::HeldBytes() const -> std::size_t {
  const auto diagram_bytes = [](const auto& of) {
    return of.diagram.HeldBytes() +
           (of.level_of_input.size() * sizeof(std::uint32_t));
  };
  const IndependentDraw& draw = distribution_->draw;
  const std::size_t words =
      draw.order.size() + draw.inputs.size() + draw.asked.size();
  return sizeof(Distribution) + draw.circuit.HeldBytes() +
         distribution_->asked.HeldBytes() + (words * sizeof(std::uint32_t)) +
         std::visit(
             Overloaded{
                 [&](const DiagramOfAnswers& of) { return diagram_bytes(of); },
                 [](const ListOfAnswers& of) {
                   return std::accumulate(
                       of.answers.begin(), of.answers.end(), std::size_t{0},
                       [](std::size_t bytes, const std::vector<bool>& answer) {
                         return bytes + (answer.size() / 8) +
                                sizeof(std::vector<bool>);
                       });
                 },
                 [&](const DiagramCoveringAnswers& of) {
                   return diagram_bytes(of) + (of.condition.has_value()
                                                   ? of.condition->HeldBytes()
                                                   : 0);
                 },
                 [](const AnswersInParts& of) {
                   std::size_t bytes = 0;
                   for (const PartOfAnswers& part : of.parts) {
                     bytes += part.sampler.HeldBytes() +
                              (part.places.size() * sizeof(std::size_t));
                   }
                   return bytes;
                 }},
             distribution_->answers);
}

}  // namespace lyra::runtime

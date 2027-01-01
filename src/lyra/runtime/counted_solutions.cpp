#include "lyra/runtime/counted_solutions.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iterator>
#include <map>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <tuple>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/component_key.hpp"
#include "lyra/runtime/constraint_bits.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_sampler.hpp"
#include "lyra/runtime/constraint_sat.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/distinct_values.hpp"
#include "lyra/runtime/equivalence_classes.hpp"
#include "lyra/runtime/linear_relation.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/relation_tree.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/sums_and_distances.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_offsets.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/runtime/values_by_slacks.hpp"
#include "lyra/runtime/ways_by_number.hpp"
#include "lyra/runtime/weighed_totals.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kWordBits = 64;

// How many numbers a value may be for a condition on it alone to be tried with
// each of them.
constexpr std::uint64_t kMostTried = 256;
// How many numbers that do not do are tried to find one solution before the
// search is given up, or left to a solver, which first has to be told every
// gate of what the values meet.
constexpr std::size_t kMostSearched = 64;
// How many numbers, or sets of numbers alike, a value may be to be fixed to
// each of them.
constexpr std::uint64_t kMostBranches = 1024;
// How often bounds of sums narrow the values before the rest is left to the
// count, since each round may take as little as one number from one value.
constexpr int kMostRoundsOfBounds = 16;
// How many values are fixed one inside another.
constexpr int kDeepest = 512;
// How the budget is spent. Everything a count does is taken from it, each as
// the visits of a term that take about as long: values and relations copied,
// gates made, bytes of tables kept, words of counts read, and what its diagrams
// and its searches spend of the call's work. A budget is named by how many
// nodes one diagram may make, and allows as much work as making this many times
// that.
constexpr std::size_t kVisitsToANode = 3;
constexpr std::size_t kCopiesToAVisit = 8;
constexpr std::size_t kBytesToAVisit = 32;
constexpr std::size_t kWordsReadToAVisit = 32;

// A part of the problem whose values its relations tie as a tree is counted
// over that, tried first since what the tree costs follows how the values are
// tied and not how many numbers they may be. One part in this many of the
// budget is the most it may take before other ways are tried.
constexpr std::size_t kShareToTree = 4;

// Any other part is answered within a small budget first and within one some
// times as large each time that does not do, by a count and then by draws that
// are checked, so that what it costs follows the cheaper of the two and not the
// largest budget. Checks are tried once before the first count, within little:
// a budget too small for a count of most problems is already enough for draws
// of many. The diagram tried of a whole component may have as many nodes as the
// budget names, and one tried once values are fixed few enough to try often.
constexpr std::size_t kNodesBeforeCounting = std::size_t{1} << 11U;
constexpr std::size_t kFirstNodes = std::size_t{1} << 14U;
constexpr std::size_t kTimesMoreNodes = 4;
constexpr std::size_t kMostNodesLater = 2048;
// One part in how many of what a count costs may be diagrams that did not fit.
constexpr std::size_t kMostInVain = 5;
// How many gates a condition may be for each node its diagram may have: past
// that, reading them costs more than the diagram could save.
constexpr std::size_t kGatesToANode = 2;

// The work planned beside each node of a round's budget smaller than the
// question's: about what a count within as many nodes may take, and as much
// again for draws to check.
constexpr std::size_t kWorkToANodeOfARound = 6;
// What finding which relations to count, before draws are checked against the
// rest, may take of a budget's work, one part in how many.
constexpr std::size_t kShareToCover = 4;
// The most the same may take, of all the work a question may plan on, where
// draws by what sums of the values may be already answer, which leaves it only
// to find a faster way. One part in how many.
constexpr std::size_t kShareToDoBetter = 64;
// What each set of draws that shows which relations are broken most may take of
// it. It is a part of the one above, the counts those draws ask for being the
// rest.
constexpr std::size_t kShareToTry = 24;
// What a part that is neither counted nor drawn and checked may take of the
// work planned, one part in how many: stating it over its bits, and one draw by
// steps.
constexpr std::size_t kShareToState = 32;
constexpr std::size_t kShareToADraw = 8;
// The nodes one step may count within, as a part of the work planned. A draw
// takes many steps, and trying how large they may be takes some tens more.
constexpr std::size_t kWorkToANodeOfAStep = 1024;
// A part begun late plans on one part in this many of what the first one does.
constexpr std::size_t kShareLate = 16;

// A number for each value drawn.
using DrawnNumbers = std::vector<std::pair<LeafId, std::uint64_t>>;

using NodeIndex = std::uint32_t;

// A component that can be drawn, met under the numbers `named`, or under those
// it was made under where there are none.
struct DrawablePart {
  NodeIndex node = 0;
  std::optional<NumbersInOrder> named;
};

// Values, those among them that are fixed, those free to be any of some
// numbers, components no relation ties to each other, and those another tells,
// each told only by ones after it or by none of these.
struct ProductOfParts {
  DrawnNumbers fixed;
  std::vector<std::pair<LeafId, ValueSet>> free;
  std::vector<DrawablePart> parts;
  std::vector<std::pair<ValueAtOffset, std::uint32_t>> told;
};

// The numbers one count stands for: a single one, one of a run and those as far
// into each run like it, or all of a set nothing tells apart.
struct OneNumber {
  std::uint64_t number = 0;
};
struct NumberOfLikeRuns {
  LikeRuns runs;
  std::size_t offset = 0;
};
struct NumberOfAlike {
  std::size_t at = 0;
};
using NumbersOfABranch =
    std::variant<OneNumber, NumberOfLikeRuns, NumberOfAlike>;

struct Branch {
  NumbersOfABranch numbers;
  // How many numbers it stands for.
  Natural times;
  // How many solutions there are in this branch and those before it, which a
  // draw finds its branch by.
  Natural up_to;
  // What is left where the value is the first of its numbers.
  ProductOfParts rest;
};
// One value fixed to each number it may be.
struct FixedValue {
  LeafId leaf;
  std::vector<Branch> branches;
};
// A value of `width` bits some of which are drawn.
struct LeafOfBits {
  LeafId leaf;
  std::uint32_t width = 0;
  LeafBits bits;
};
// The bits of some values, drawn together.
struct DrawnBits {
  ConstraintSampler sampler;
  // The values whose bits they are, in turn.
  std::vector<LeafOfBits> leaves;
};
// The number of each of `leaves` where the bits of all of them, in turn, are
// `bits`.
auto NumbersOf(
    std::span<const LeafOfBits> leaves, const std::vector<bool>& bits)
    -> DrawnNumbers {
  DrawnNumbers numbers;
  numbers.reserve(leaves.size());
  std::size_t next = 0;
  for (const LeafOfBits& of : leaves) {
    std::uint64_t low = 0;
    for (std::uint32_t i = 0; i < of.bits.chosen; ++i) {
      low |= std::uint64_t{bits[next++] ? 1U : 0U} << i;
    }
    numbers.emplace_back(of.leaf, of.bits.Extended(low, of.width));
  }
  return numbers;
}

// What the values of a component are drawn from where some of its relations
// hold.
using Covering = std::variant<ProductOfParts, ValuesBySlacks, WeighedTotals>;

// The values of a component drawn where only some of its relations hold, each
// draw kept where the others hold too, so that every solution is as likely as
// any other. Only a relation the values drawn decide can be checked on them:
// whether values that are not drawn can complete them is for the count to say.
struct CheckedDraws {
  // The values and the bits of a circuit that are a value's lowest.
  struct ValueRead {
    LeafId leaf;
    std::vector<std::uint32_t> inputs;
  };

  // Where the relations that are not left out hold.
  Covering covering;
  // By the values.
  std::vector<ValueRead> values;
  std::uint32_t input_count = 0;
  // Whether each relation holds, true throughout for one that is counted.
  CircuitFunction relations;

  // Whether each relation holds where the values are `drawn`.
  [[nodiscard]] auto TruthsAt(
      std::span<const std::pair<LeafId, std::uint64_t>> drawn) const
      -> std::vector<bool> {
    std::vector<bool> bits(input_count, false);
    for (const auto& [leaf, number] : drawn) {
      const auto read =
          std::ranges::lower_bound(values, leaf, {}, &ValueRead::leaf);
      for (std::size_t i = 0; i < read->inputs.size(); ++i) {
        bits[read->inputs[i]] = ((number >> i) & 1U) != 0;
      }
    }
    return relations.At(bits);
  }
  // What one draw and its check take, as visits of a term.
  [[nodiscard]] auto CostOfADraw() const -> std::size_t {
    return 1 + values.size() + relations.CostOfOnce();
  }
};
// What checking one of those draws says: whether it is kept, and whether each
// relation holds, which is not asked where those counted already do not.
struct DrawChecked {
  bool is_kept = false;
  std::vector<bool> holds;
};
// The values of a component drawn from one solution found at random by drawing
// some of them again and again: at each step a block of them, picked at random,
// from the solutions that have the others as they are, each as likely as any
// other (blocked Gibbs sampling; Jensen, Kong and Kjaerulff, IJHCS 42, 1995).
// Such a step leaves a solution that is as likely as any other as likely, so
// the more there are, and the more values each draws, the less the first
// solution shows.
struct BlockedWalk {
  // Each value, then each relation.
  NumberedTerms text;
  // What each value may be, and the places of those asked for.
  std::vector<ValueSet> domains;
  std::vector<std::size_t> asked;
  // The same in bits, for a solver to find a solution by.
  ConstraintCircuit circuit;
  CircuitLiteral condition;
  std::vector<std::uint32_t> inputs;
  // The values asked for, in the order of `asked`.
  std::vector<LeafOfBits> leaves;
  // The budget of nodes a step is counted within, how many values it draws
  // again, and how many steps a draw takes.
  std::size_t nodes_of_a_step = 0;
  std::size_t block = 0;
  std::size_t steps = 0;
};
// Whether the component has a solution is all there is to know of it.
struct NothingDrawn {};

struct DrawableComponent {
  // None where it was not counted.
  std::optional<Natural> count;
  NumbersInOrder numbers;
  std::vector<std::pair<LeafId, Sort>> sorts;
  std::variant<
      NothingDrawn, RelationTree, DrawnBits, FixedValue, CheckedDraws,
      BlockedWalk>
      drawn_by;

  // Whether each solution is as likely to be drawn as any other.
  [[nodiscard]] auto Uniform() const -> bool {
    return std::visit(
        Overloaded{
            [](const NothingDrawn&) { return true; },
            [](const RelationTree&) { return true; },
            [](const DrawnBits&) { return true; },
            [](const FixedValue&) { return true; },
            [](const CheckedDraws&) { return true; },
            [](const BlockedWalk&) { return false; }},
        drawn_by);
  }
};

// Sets how many values a step of `walk` draws and how many steps it takes, by
// trying some, so that those of a draw cost about `work_of_a_draw` at most;
// false where it has no solution.
[[nodiscard]] auto PlanSteps(
    BlockedWalk& walk, std::size_t work_of_a_draw, RandomizeWork& work) -> bool;

// The solution `walk` ends at; none where it has none.
[[nodiscard]] auto SolutionAfterSteps(
    const BlockedWalk& walk, DrawRng& rng, RandomizeWork& work)
    -> std::optional<DrawnNumbers>;

[[noreturn]] void FailSolutionLost() {
  throw InternalError(
      "CountedSolutions: values known to have a solution have none -- please "
      "report this as a bug");
}

auto BytesOf(const ProductOfParts& product) -> std::size_t {
  std::size_t bytes = sizeof(ProductOfParts) +
                      (product.fixed.size() * sizeof(product.fixed.front())) +
                      (product.told.size() * sizeof(product.told.front()));
  for (const auto& [leaf, numbers] : product.free) {
    bytes += sizeof(product.free.front()) + numbers.HeldBytes();
  }
  for (const DrawablePart& part : product.parts) {
    bytes += sizeof(DrawablePart) +
             (part.named.has_value() ? part.named->HeldBytes() : 0);
  }
  return bytes;
}

auto BytesOf(const Covering& covering) -> std::size_t {
  return std::visit(
      Overloaded{
          [](const ProductOfParts& product) { return BytesOf(product); },
          [](const ValuesBySlacks& values) { return values.HeldBytes(); },
          [](const WeighedTotals& values) { return values.HeldBytes(); }},
      covering);
}

auto BytesOf(const DrawableComponent& component) -> std::size_t {
  return sizeof(DrawableComponent) + component.numbers.HeldBytes() +
         (component.count.has_value() ? component.count->HeldBytes() : 0) +
         (component.sorts.size() * sizeof(component.sorts.front())) +
         std::visit(
             Overloaded{
                 [](const NothingDrawn&) { return std::size_t{0}; },
                 [](const RelationTree& tree) { return tree.HeldBytes(); },
                 [](const DrawnBits& bits) {
                   return bits.sampler.HeldBytes() +
                          (bits.leaves.size() * sizeof(LeafOfBits));
                 },
                 [](const CheckedDraws& of) {
                   std::size_t bytes =
                       BytesOf(of.covering) + of.relations.HeldBytes();
                   for (const CheckedDraws::ValueRead& value : of.values) {
                     bytes += sizeof(CheckedDraws::ValueRead) +
                              (value.inputs.size() * sizeof(std::uint32_t));
                   }
                   return bytes;
                 },
                 [](const BlockedWalk& of) {
                   std::size_t bytes =
                       of.circuit.HeldBytes() + of.text.HeldBytes() +
                       (of.asked.size() * sizeof(std::size_t)) +
                       (of.inputs.size() * sizeof(std::uint32_t)) +
                       (of.leaves.size() * sizeof(LeafOfBits));
                   for (const ValueSet& numbers : of.domains) {
                     bytes += sizeof(ValueSet) + numbers.HeldBytes();
                   }
                   return bytes;
                 },
                 [](const FixedValue& of) {
                   std::size_t bytes = 0;
                   for (const Branch& branch : of.branches) {
                     bytes += sizeof(Branch) + branch.times.HeldBytes() +
                              branch.up_to.HeldBytes() + BytesOf(branch.rest);
                   }
                   return bytes;
                 }},
             component.drawn_by);
}

// What a term asked for is made of, the least significant part first: numbers
// known at once, and values.
struct AskedPart {
  std::variant<std::uint64_t, LeafId> of;
  std::uint32_t width = 0;
};
struct AskedTerm {
  std::uint32_t width = 0;
  std::vector<AskedPart> parts;
};

// A part of the problem answered by itself, and the values here that it was
// asked about, in turn.
struct AnsweredPart {
  std::shared_ptr<const CountedSolutions> solutions;
  std::vector<LeafId> asked;
};

struct CountedProblem {
  std::vector<AskedTerm> asked;
  // None where nothing makes the conditions hold.
  std::optional<ProductOfParts> product;
  std::vector<DrawableComponent> components;
  // What no relation ties to the values of `product` but that these tell some
  // of them.
  std::vector<AnsweredPart> answered;
};

// Follows what a count found down to one solution.
class SolutionDraw {
 public:
  // `asked` is about how many values are drawn.
  SolutionDraw(
      std::span<const DrawableComponent> components, DrawRng& rng,
      RandomizeWork& work, std::size_t asked)
      : components_(components), rng_(&rng), work_(&work) {
    drawn_.reserve(asked);
  }

  // Whether there is one.
  auto Draw(const ProductOfParts& product) -> bool {
    return DrawSince(drawn_.size(), product);
  }

  // One draw of what draws are checked on: whether it is one of the solutions
  // `covering` is to give; none where there is no draw.
  auto DrawOnce(const Covering& covering) -> std::optional<bool> {
    return std::visit(
        Overloaded{
            [&](const ProductOfParts& product) {
              return Draw(product) ? std::optional(true) : std::nullopt;
            },
            [&](const ValuesBySlacks& values) -> std::optional<bool> {
              const auto [is_solution, words] = values.DrawOnce(*rng_, drawn_);
              work_->Spend(words / kWordsReadToAVisit);
              return is_solution;
            },
            [&](const WeighedTotals& values) -> std::optional<bool> {
              const auto [is_solution, words] = values.DrawOnce(*rng_, drawn_);
              work_->Spend(words / kWordsReadToAVisit);
              return is_solution;
            }},
        covering);
  }

  // One draw and what checking it says; none where there is no draw.
  auto DrawOnce(const CheckedDraws& of) -> std::optional<DrawChecked> {
    const std::size_t first = drawn_.size();
    work_->Spend(of.CostOfADraw());
    const std::optional<bool> is_solution = DrawOnce(of.covering);
    if (!is_solution.has_value()) {
      return std::nullopt;
    }
    if (!*is_solution) {
      return DrawChecked{};
    }
    std::vector<bool> holds = of.TruthsAt(std::span(drawn_).subspan(first));
    const bool is_kept = !std::ranges::contains(holds, false);
    return DrawChecked{.is_kept = is_kept, .holds = std::move(holds)};
  }

  // The same of a problem that has a solution of each part answered by itself.
  auto Draw(const CountedProblem& problem) -> bool {
    const std::size_t first = drawn_.size();
    for (const AnsweredPart& part : problem.answered) {
      if (!part.solutions->DrawNumbers(part.asked, *rng_, *work_, drawn_)) {
        return false;
      }
    }
    return problem.product.has_value() && DrawSince(first, *problem.product);
  }

  // The values drawn and the number of each, by the values.
  [[nodiscard]] auto InOrder() && -> DrawnNumbers {
    std::ranges::sort(drawn_, {}, &std::pair<LeafId, std::uint64_t>::first);
    return std::move(drawn_);
  }

 private:
  // Draws `product`, some values of which those drawn from `first` on may tell.
  auto DrawSince(std::size_t first, const ProductOfParts& product) -> bool {
    drawn_.insert(drawn_.end(), product.fixed.begin(), product.fixed.end());
    for (const auto& [leaf, numbers] : product.free) {
      drawn_.emplace_back(leaf, numbers.Draw(*rng_));
    }
    for (const DrawablePart& part : product.parts) {
      if (!Draw(part)) {
        return false;
      }
    }
    // Those one value tells lie beside each other, so it is looked up once.
    std::optional<std::pair<LeafId, std::uint64_t>> from;
    for (const auto& [told, width] : product.told | std::views::reverse) {
      if (!from.has_value() || from->first != told.from) {
        from = *std::ranges::find(
            std::span(drawn_).subspan(first), told.from,
            &std::pair<LeafId, std::uint64_t>::first);
      }
      drawn_.emplace_back(
          told.leaf, (from->second + told.plus) & value::LowBits(width));
    }
    return true;
  }

  auto Draw(const DrawablePart& part) -> bool {
    const DrawableComponent& component = components_[part.node];
    const std::size_t first = drawn_.size();
    if (!Draw(component)) {
      return false;
    }
    if (part.named.has_value()) {
      Rename(component, first, [&](Sort sort, std::uint64_t number) {
        return component.numbers.Renamed(sort, number, *part.named);
      });
    }
    return true;
  }

  // Replaces the number of each value drawn since `first` whose sort lets its
  // numbers be renamed.
  template <class By>
  void Rename(
      const DrawableComponent& component, std::size_t first, const By& by) {
    for (auto& [leaf, number] : std::span(drawn_).subspan(first)) {
      const auto sort = std::ranges::find(
          component.sorts, leaf, &std::pair<LeafId, Sort>::first);
      if (sort != component.sorts.end()) {
        number = by(sort->second, number);
      }
    }
  }

  auto Draw(const DrawableComponent& component) -> bool {
    return std::visit(
        Overloaded{
            [](const NothingDrawn&) { return true; },
            [&](const RelationTree& tree) {
              work_->Spend(tree.Draw(*rng_, drawn_) / kWordsReadToAVisit);
              return true;
            },
            [&](const DrawnBits& bits) {
              const auto held = bits.sampler.Draw(*rng_, *work_);
              if (!held.has_value()) {
                return false;
              }
              const DrawnNumbers numbers = NumbersOf(bits.leaves, *held);
              drawn_.insert(drawn_.end(), numbers.begin(), numbers.end());
              return true;
            },
            [&](const FixedValue& of) { return Draw(component, of); },
            [&](const CheckedDraws& of) {
              const std::size_t first = drawn_.size();
              while (true) {
                const std::optional<DrawChecked> draw = DrawOnce(of);
                if (!draw.has_value() || draw->is_kept) {
                  return draw.has_value();
                }
                drawn_.resize(first);
              }
            },
            [&](const BlockedWalk& walk) {
              const auto numbers = SolutionAfterSteps(walk, *rng_, *work_);
              if (!numbers.has_value()) {
                return false;
              }
              drawn_.insert(drawn_.end(), numbers->begin(), numbers->end());
              return true;
            }},
        component.drawn_by);
  }

  auto Draw(const DrawableComponent& component, const FixedValue& of) -> bool {
    const auto branch = std::ranges::upper_bound(
        of.branches, Natural::DrawBelow(*rng_, *component.count), {},
        &Branch::up_to);
    const std::size_t first = drawn_.size();
    if (!Draw(branch->rest)) {
      return false;
    }
    drawn_.emplace_back(of.leaf, 0);
    const auto exchange = [&](Sort sort, std::uint64_t a, std::uint64_t b) {
      Rename(component, first, [&](Sort of_sort, std::uint64_t number) {
        if (of_sort != sort || (number != a && number != b)) {
          return number;
        }
        return number == a ? b : a;
      });
    };
    const NumbersInOrder& numbers = component.numbers;
    std::visit(
        Overloaded{
            [&](const OneNumber& one) { drawn_.back().second = one.number; },
            [&](const NumberOfLikeRuns& like) {
              const auto& [start, length, count] = like.runs;
              drawn_.back().second = numbers.named[start + like.offset].number;
              const std::size_t run = DrawBelow(*rng_, count);
              for (std::size_t i = 0; run != 0 && i < length; ++i) {
                const NumbersInOrder::Named& a = numbers.named[start + i];
                const NumbersInOrder::Named& b =
                    numbers.named[start + (run * length) + i];
                exchange(a.sort, a.number, b.number);
              }
            },
            [&](const NumberOfAlike& of_alike) {
              const NumbersInOrder::Alike& alike = numbers.alike[of_alike.at];
              drawn_.back().second = alike.numbers.Least();
              exchange(
                  alike.sort, alike.numbers.Least(), alike.numbers.Draw(*rng_));
            }},
        branch->numbers);
    return true;
  }

  std::span<const DrawableComponent> components_;
  DrawRng* rng_;
  RandomizeWork* work_;
  DrawnNumbers drawn_;
};

// A component that has a solution, and one of them, by the places of its
// values, where one was found.
struct SolvableComponent {
  Component component;
  std::optional<std::vector<std::uint64_t>> solution;
};

// What some conditions that can hold together leave of the values they read:
// components no condition ties to each other. One more condition then bears on
// those whose values it reads alone.
struct HeldTogether {
  std::vector<SolvableComponent> parts;
  // The place in `parts` of the one each value is in, by its leaf.
  std::vector<std::size_t> part_of;
};

// The parts of what is held that some conditions read, as they are where these
// hold too.
struct JoinedParts {
  // Whether they can; none where more numbers would have to be tried, and the
  // parts are then what is left if they can.
  std::optional<bool> holds;
  std::vector<SolvableComponent> parts;
  // The places of the parts these are what becomes of.
  std::vector<std::size_t> replaced;
};

// The conditions of a question held together, and the terms asked about, each a
// condition that can be held with them.
struct StatedTogether {
  HeldTogether held;
  // Whether the conditions can hold; none where more numbers would have to be
  // tried.
  std::optional<bool> holds;
  std::vector<TermId> asked;
};

// Works out one problem: its solutions, to draw from, how many there are, or
// what can hold beside its conditions.
class SolutionCounter {
 public:
  SolutionCounter(const NumberedTerms& text, RandomizeWork& work)
      : terms_(text.list), facts_(terms_), work_(&work) {
  }
  // One that knows of the terms what `other` does, and nothing it counted.
  SolutionCounter(const SolutionCounter& other, RandomizeWork& work)
      : terms_(other.terms_),
        facts_(other.facts_, terms_),
        work_(&work),
        is_asked_(other.is_asked_),
        visited_before_(terms_.Visited()),
        spent_(terms_.Size() / kCopiesToAVisit) {
  }
  SolutionCounter(const SolutionCounter&) = delete;
  auto operator=(const SolutionCounter&) -> SolutionCounter& = delete;
  SolutionCounter(SolutionCounter&&) = delete;
  auto operator=(SolutionCounter&&) -> SolutionCounter& = delete;
  ~SolutionCounter() = default;

  // The solutions of the problem, each part of them being what `parts` answers,
  // or worked out here where there is none.
  auto Solutions(
      std::span<const TermId> roots, std::size_t conditions,
      const QuestionBudget& budget,
      const PartAnswers* parts) && -> CountedProblem {
    budget_ = budget;
    CountedProblem out;
    if (auto all = WholeProblem(roots, conditions, out.asked)) {
      AddSolutions(*std::move(all), parts, out);
    }
    SpendDone();
    out.components = std::move(components_);
    return out;
  }

  // How many solutions the problem has; none where the budget does not count
  // them.
  auto Count(
      std::span<const TermId> roots, std::size_t conditions,
      const QuestionBudget& budget) -> std::optional<Natural> {
    budget_ = budget;
    std::vector<AskedTerm> asked;
    std::optional<Component> all = WholeProblem(roots, conditions, asked);
    if (!all.has_value()) {
      return Natural{};
    }
    ProductOfParts product;
    auto parts = PartsOf(*std::move(all), product);
    if (!parts.has_value()) {
      return Natural{};
    }
    const std::size_t begun_at = SpentOfTheCall();
    Natural count{1};
    for (Component& part : *parts) {
      if (AddFree(part, product)) {
        continue;
      }
      std::optional<DrawablePart> counted;
      for (const QuestionBudget& round :
           RoundsWithin(BudgetOfNextPart(begun_at))) {
        counted = CountWithin(round.nodes, part);
        if (counted.has_value()) {
          break;
        }
      }
      if (!counted.has_value()) {
        return std::nullopt;
      }
      count = count * *components_[counted->node].count;
    }
    for (const auto& [leaf, numbers] : product.free) {
      count = count * numbers.Count();
    }
    return count;
  }

  // Draws the values of `walk` asked for at the places `block` names again,
  // `numbers` then holding each beside the others; false, changing none, where
  // counting what they may be together costs too much.
  auto DrawBlock(
      const BlockedWalk& walk, const std::vector<bool>& block,
      DrawnNumbers& numbers, DrawRng& rng) && -> bool {
    const std::size_t values = walk.domains.size();
    const auto roots = std::span(walk.text.roots);
    const std::vector<LeafId> leaves = terms_.LeavesRead(roots.first(values));
    Component all{.leaves = leaves, .domains = walk.domains, .relations = {}};
    is_asked_.resize(terms_.Size(), false);
    for (std::size_t i = 0; i < walk.asked.size(); ++i) {
      const std::size_t place = walk.asked[i];
      if (block[i]) {
        is_asked_[leaves[place].at] = true;
      } else {
        all.domains[place] = ValueSet::Of(numbers[i].second);
      }
    }
    BeginWithin(walk.nodes_of_a_step);
    spent_ += terms_.Size() / kCopiesToAVisit;
    CountedProduct settled;
    if (!AddConjuncts(roots.subspan(values), all.relations) ||
        !Settle(all, std::vector<bool>(values, true), settled.product)) {
      FailSolutionLost();
    }
    const auto counted =
        CountParts(std::move(all), Progress{}, std::move(settled));
    SpendDone();
    if (!counted.has_value()) {
      return false;
    }
    if (counted->count.IsZero()) {
      FailSolutionLost();
    }
    SolutionDraw draw(components_, rng, *work_, leaves.size());
    if (!draw.Draw(counted->product)) {
      FailSolutionLost();
    }
    for (const auto& [leaf, number] : std::move(draw).InOrder()) {
      const auto place = static_cast<std::size_t>(
          std::ranges::lower_bound(leaves, leaf) - leaves.begin());
      const auto at = std::ranges::lower_bound(walk.asked, place);
      numbers[static_cast<std::size_t>(at - walk.asked.begin())].second =
          number;
    }
    return true;
  }

  // Spends of the call's work what was done here since the last time.
  void SpendDone() {
    work_->Spend(DoneHere());
    spent_ = 0;
    visited_before_ = terms_.Visited();
  }

  auto Largest(std::span<const TermId> roots, std::size_t conditions)
      -> std::optional<LargestNumbers> {
    const std::vector<TermId> stated = InParts(roots);
    std::vector<TermId> read(
        stated.begin(),
        stated.begin() + static_cast<std::ptrdiff_t>(conditions));
    std::vector<TermId> relations = read;
    std::vector<LeafId> numbers;
    for (const TermId term : std::span(stated).subspan(conditions)) {
      const auto* leaf = std::get_if<LeafTerm>(&terms_[term]);
      if (leaf != nullptr) {
        numbers.push_back(leaf->leaf);
      } else {
        numbers.push_back(terms_.Leaf(terms_.WidthOf(term)));
        relations.push_back(terms_.Equal(terms_.TermOf(numbers.back()), term));
      }
      read.push_back(terms_.TermOf(numbers.back()));
    }
    read.insert(read.end(), relations.begin(), relations.end());
    HeldTogether held = AnythingOf(read);
    JoinedParts joined = Joined(held, relations);
    const std::optional<bool> holds = joined.holds;
    if (!holds.has_value()) {
      return std::nullopt;
    }
    if (!*holds) {
      return LargestNumbers{.each = std::nullopt};
    }
    Take(held, std::move(joined));
    std::vector<std::uint64_t> each;
    each.reserve(numbers.size());
    for (const LeafId number : numbers) {
      const Component& part = held.parts[held.part_of[number.at]].component;
      const std::optional<std::uint64_t> largest =
          SearchLargest(part, part.PlaceOf(number));
      if (!largest.has_value()) {
        return std::nullopt;
      }
      each.push_back(*largest);
    }
    return LargestNumbers{.each = std::move(each)};
  }

  auto Together(std::span<const TermId> roots, std::size_t conditions)
      -> StatedTogether {
    const std::vector<TermId> stated = InParts(roots);
    HeldTogether held = AnythingOf(stated);
    JoinedParts joined = Joined(held, std::span(stated).first(conditions));
    const std::optional<bool> holds = joined.holds;
    Take(held, std::move(joined));
    return {
        .held = std::move(held),
        .holds = holds,
        .asked = {
            stated.begin() + static_cast<std::ptrdiff_t>(conditions),
            stated.end()}};
  }

  // What becomes of the parts of `held` that `conditions` read where these hold
  // too. Whether they can is settled by the solution known of those parts where
  // that makes them hold, or does once the values they read are moved, and only
  // then by looking for another, so that one more condition mostly costs what
  // reads the values it reads.
  auto Joined(const HeldTogether& held, std::span<const TermId> conditions)
      -> JoinedParts {
    const std::vector<LeafId> read = terms_.LeavesRead(conditions);
    std::vector<std::size_t> tied;
    tied.reserve(read.size());
    for (const LeafId leaf : read) {
      tied.push_back(held.part_of[leaf.at]);
    }
    std::ranges::sort(tied);
    const auto repeated = std::ranges::unique(tied);
    tied.erase(repeated.begin(), repeated.end());
    struct HeldValue {
      LeafId leaf;
      const ValueSet* numbers = nullptr;
      std::uint64_t in_solution = 0;
    };
    std::vector<HeldValue> values;
    Component all;
    bool solved = true;
    for (const std::size_t at : tied) {
      const auto& [part, solution] = held.parts[at];
      solved = solved && solution.has_value();
      for (std::size_t place = 0; place < part.leaves.size(); ++place) {
        values.push_back(
            {.leaf = part.leaves[place],
             .numbers = &part.domains[place],
             .in_solution = solution.has_value() ? (*solution)[place] : 0});
      }
      all.relations.insert(
          all.relations.end(), part.relations.begin(), part.relations.end());
    }
    std::ranges::sort(values, {}, &HeldValue::leaf);
    std::vector<std::uint64_t> solution;
    solution.reserve(values.size());
    for (const HeldValue& value : values) {
      all.leaves.push_back(value.leaf);
      all.domains.push_back(*value.numbers);
      solution.push_back(value.in_solution);
    }
    spent_ += all.leaves.size() + all.relations.size();
    std::vector<bool> changed(all.leaves.size(), false);
    for (const LeafId leaf : read) {
      changed[all.PlaceOf(leaf)] = true;
    }
    std::vector<TermId> held_before = all.relations;
    if (!AddConjuncts(conditions, all.relations) || !NarrowAll(all, changed)) {
      return {.holds = false, .parts = {}, .replaced = {}};
    }
    solved =
        solved && (Holds(conditions, all.leaves, solution) ||
                   SolvedByMoving(all, std::move(held_before), read, solution));
    const std::vector<LeafId> leaves = all.leaves;
    JoinedParts out{.holds = true, .parts = {}, .replaced = std::move(tied)};
    for (Component& part : Split(std::move(all))) {
      SolvableComponent& of = out.parts.emplace_back();
      if (solved) {
        of.solution.emplace();
        for (const LeafId leaf : part.leaves) {
          const auto at = std::ranges::lower_bound(leaves, leaf);
          of.solution->push_back(
              solution[static_cast<std::size_t>(at - leaves.begin())]);
        }
      } else {
        std::size_t tries = TriesFor(part);
        NumbersFound found;
        const std::optional<bool> holds = SearchPart(part, tries, found);
        if (holds.has_value() && !*holds) {
          return {.holds = false, .parts = {}, .replaced = {}};
        }
        if (holds.has_value()) {
          of.solution = std::move(found).Of(part);
        } else {
          out.holds = std::nullopt;
        }
      }
      of.component = std::move(part);
    }
    return out;
  }

  // Makes `joined` what is held of the values it reads.
  static void Take(HeldTogether& held, JoinedParts joined) {
    for (const std::size_t at : joined.replaced) {
      held.parts[at] = {};
    }
    for (SolvableComponent& part : joined.parts) {
      for (const LeafId leaf : part.component.leaves) {
        if (leaf.at >= held.part_of.size()) {
          held.part_of.resize(leaf.at + 1, 0);
        }
        held.part_of[leaf.at] = held.parts.size();
      }
      held.parts.push_back(std::move(part));
    }
  }

  // About how many bytes what is known of the terms takes.
  [[nodiscard]] auto HeldBytes() const -> std::size_t {
    return terms_.HeldBytes() + facts_.HeldBytes();
  }

 private:
  // The numbers a search fixed values to and those it told by others, each told
  // by one after it or by a value fixed.
  class NumbersFound {
   public:
    void Fix(LeafId leaf, std::uint64_t number) {
      product_.fixed.emplace_back(leaf, number);
    }
    // Where settling a component puts what it takes out of it.
    [[nodiscard]] auto TakenOut() -> ProductOfParts& {
      return product_;
    }

    // How much was found so far, and going back to it.
    struct Mark {
      std::size_t fixed = 0;
      std::size_t told = 0;
    };
    [[nodiscard]] auto Now() const -> Mark {
      return {.fixed = product_.fixed.size(), .told = product_.told.size()};
    }
    void BackTo(const Mark& mark) {
      product_.fixed.resize(mark.fixed);
      product_.told.erase(
          product_.told.begin() + static_cast<std::ptrdiff_t>(mark.told),
          product_.told.end());
    }

    // The number of each value of `component`, by its place, every one of which
    // was found.
    [[nodiscard]] auto Of(
        const Component& component) && -> std::vector<std::uint64_t> {
      std::vector<std::uint64_t> numbers(component.leaves.size(), 0);
      for (const auto& [leaf, number] : product_.fixed) {
        numbers[component.PlaceOf(leaf)] = number;
      }
      for (const auto& [told, width] : product_.told | std::views::reverse) {
        numbers[component.PlaceOf(told.leaf)] =
            (numbers[component.PlaceOf(told.from)] + told.plus) &
            value::LowBits(width);
      }
      return numbers;
    }

   private:
    ProductOfParts product_;
  };

  // The values `roots` read, under no condition, all of them asked for, so that
  // a search says what each is.
  auto AnythingOf(std::span<const TermId> roots) -> HeldTogether {
    JoinedParts anything{.holds = true, .parts = {}, .replaced = {}};
    for (Component& part : Split(AnyValuesOf(roots))) {
      std::vector<std::uint64_t> least(part.leaves.size(), 0);
      anything.parts.push_back(
          {.component = std::move(part), .solution = std::move(least)});
    }
    is_asked_.assign(is_asked_.size(), true);
    HeldTogether held;
    Take(held, std::move(anything));
    return held;
  }

  // Whether `conditions` hold where each of `leaves`, which are all they read,
  // is the number at its place in `numbers`.
  auto Holds(
      std::span<const TermId> conditions, std::span<const LeafId> leaves,
      std::span<const std::uint64_t> numbers) -> bool {
    const auto number_of = [&](LeafId leaf) {
      const auto at = std::ranges::lower_bound(leaves, leaf);
      return numbers[static_cast<std::size_t>(at - leaves.begin())];
    };
    std::vector<TermId> others;
    for (const TermId condition : conditions) {
      const auto only = facts_.OnlyLeafOf(condition);
      if (only.has_value()) {
        if (const auto& holds = facts_.NumbersWhere(condition)) {
          if (!holds->Contains(number_of(*only))) {
            return false;
          }
          continue;
        }
      }
      others.push_back(condition);
    }
    LeafTerms by;
    for (const LeafId leaf : terms_.LeavesRead(others)) {
      by.emplace(
          leaf,
          terms_.Number(number_of(leaf), terms_.WidthOf(terms_.TermOf(leaf))));
    }
    SubstituteEach(others, by);
    return std::ranges::all_of(
        others, [&](TermId term) { return terms_.IsHeld(term, true); });
  }

  // Whether moving `moved`, in increasing order, to other numbers they may be
  // makes `solution`, a number for each value of `component`, one of it, which
  // it then is. It was one before the component was narrowed, when its
  // relations were `held_before`.
  auto SolvedByMoving(
      const Component& component, std::vector<TermId> held_before,
      std::span<const LeafId> moved, std::vector<std::uint64_t>& solution)
      -> bool {
    std::ranges::sort(held_before, {}, &TermId::at);
    const auto is_moved = [&](LeafId leaf) {
      return std::ranges::binary_search(moved, leaf);
    };
    Component near;
    LeafTerms by;
    for (std::size_t place = 0; place < component.leaves.size(); ++place) {
      const LeafId leaf = component.leaves[place];
      const ValueSet& domain = component.domains[place];
      if (is_moved(leaf)) {
        near.leaves.push_back(leaf);
        near.domains.push_back(domain);
      } else if (domain.Contains(solution[place])) {
        by.emplace(
            leaf, terms_.Number(
                      solution[place], terms_.WidthOf(terms_.TermOf(leaf))));
      } else {
        return false;
      }
    }
    // Narrowing a value that is moved may leave of a relation only what reads
    // others, as of an implication whose condition then holds, so a relation
    // that is new is asked whatever it reads.
    std::vector<TermId> beside;
    for (const TermId relation : component.relations) {
      if (!std::ranges::binary_search(
              held_before, relation.at, {}, &TermId::at) ||
          std::ranges::any_of(facts_.ShapeOf(relation).leaves, is_moved)) {
        beside.push_back(relation);
      }
    }
    SubstituteEach(beside, by);
    std::size_t tries = kMostSearched;
    NumbersFound found;
    std::vector<bool> every(near.leaves.size(), true);
    if (!AddConjuncts(beside, near.relations) ||
        !SearchChanged(near, std::move(every), tries, found).value_or(false)) {
      return false;
    }
    const std::vector<std::uint64_t> numbers = std::move(found).Of(near);
    for (std::size_t i = 0; i < near.leaves.size(); ++i) {
      solution[component.PlaceOf(near.leaves[i])] = numbers[i];
    }
    return true;
  }

  void SubstituteEach(std::vector<TermId>& terms, const LeafTerms& by) {
    std::vector<TermId*> places;
    places.reserve(terms.size());
    for (TermId& term : terms) {
      places.push_back(&term);
    }
    terms_.Substitute(places, by);
  }

  // The values and the relations of the problem, `asked` then saying what each
  // term asked for is made of; none where some condition is false.
  auto WholeProblem(
      std::span<const TermId> roots, std::size_t conditions,
      std::vector<AskedTerm>& asked) -> std::optional<Component> {
    std::vector<TermId> stated = InParts(roots);
    std::vector<TermId> relations;
    if (!AddConjuncts(std::span(stated).first(conditions), relations)) {
      return std::nullopt;
    }
    if (const LeafTerms told = ValuesOfKnownBits(relations); !told.empty()) {
      stated = StatedByParts(stated, told);
      relations.clear();
      if (!AddConjuncts(std::span(stated).first(conditions), relations)) {
        return std::nullopt;
      }
    }
    std::vector<TermId> of_asked;
    for (const TermId term : std::span(stated).subspan(conditions)) {
      AskedTerm& of = asked.emplace_back();
      of.width = terms_.WidthOf(term);
      AddParts(term, of.parts, of_asked);
    }
    if (!AddConjuncts(of_asked, relations)) {
      return std::nullopt;
    }
    // A value asked for is one of the problem's wherever it is read, by a
    // condition that holds however it is or by none.
    std::vector<TermId> read(
        stated.begin(),
        stated.begin() + static_cast<std::ptrdiff_t>(conditions));
    read.insert(read.end(), of_asked.begin(), of_asked.end());
    for (const LeafId leaf : asked_leaves_) {
      read.push_back(terms_.TermOf(leaf));
    }
    Component all = AnyValuesOf(read);
    for (const LeafId leaf : asked_leaves_) {
      is_asked_[leaf.at] = true;
    }
    all.relations = std::move(relations);
    return all;
  }

  // The values `roots` read, each any number its width holds, none asked for.
  auto AnyValuesOf(std::span<const TermId> roots) -> Component {
    Component all;
    all.leaves = terms_.LeavesRead(roots);
    all.domains.reserve(all.leaves.size());
    is_asked_.resize(terms_.Size(), false);
    for (const LeafId leaf : all.leaves) {
      all.domains.push_back(ValueSet::All(terms_.WidthOf(terms_.TermOf(leaf))));
    }
    return all;
  }

  struct CountedProduct {
    Natural count{1};
    ProductOfParts product;
  };

  // `roots` with every value stated as the parts it is read by, none of more
  // bits than a word, each comparison as one of each part, and what a held bit
  // decides decided. A part read by itself is then a value of its own, which
  // stands in a sum, and is chosen, apart from the bits beside it.
  auto InParts(std::span<const TermId> roots) -> std::vector<TermId> {
    std::vector<TermId> stated = StatedByParts(roots, {});
    LeafTerms joined;
    for (const auto& [leaf, edges] : terms_.EdgesRead(stated)) {
      const std::uint32_t width = terms_.WidthOf(terms_.TermOf(leaf));
      std::vector<TermId> parts;
      std::uint32_t first = 0;
      const auto part_until = [&](std::uint32_t end) {
        while (first < end) {
          const std::uint32_t of_part = std::min(end - first, kWordBits);
          parts.push_back(terms_.TermOf(terms_.Leaf(of_part)));
          first += of_part;
        }
      };
      for (const std::uint32_t edge : edges) {
        part_until(edge);
      }
      part_until(width);
      if (parts.size() > 1) {
        joined.emplace(leaf, terms_.Join(parts));
      }
    }
    return joined.empty() ? stated : StatedByParts(stated, joined);
  }

  // What each value is some bits of which `relations` say outright: those bits
  // joined to a value of the others, all there is to choose, so that a multiple
  // of four is four times any number. A value of few numbers is left whole,
  // since each of those is tried, and what it is compared with reads it whole.
  auto ValuesOfKnownBits(std::span<const TermId> relations) -> LeafTerms {
    // By the first of them, the bits of each value that are told.
    std::map<LeafId, std::map<std::uint32_t, TermId>> told;
    const auto tell = [&](TermId bits, TermId number) {
      const auto* slice = std::get_if<SliceTerm>(&terms_[bits]);
      const auto* leaf = slice == nullptr
                             ? nullptr
                             : std::get_if<LeafTerm>(&terms_[slice->of]);
      if (leaf == nullptr || !terms_.ConstantOf(number).has_value()) {
        return;
      }
      auto& of_leaf = told[leaf->leaf];
      const auto after = of_leaf.lower_bound(slice->first);
      const bool apart_above =
          after == of_leaf.end() ||
          slice->first + terms_.WidthOf(bits) <= after->first;
      const bool apart_below =
          after == of_leaf.begin() ||
          std::prev(after)->first + terms_.WidthOf(std::prev(after)->second) <=
              slice->first;
      if (apart_above && apart_below) {
        of_leaf.emplace(slice->first, number);
      }
    };
    for (const TermId relation : relations) {
      const Term term = terms_[relation];
      if (const auto* compared = std::get_if<BinaryTerm>(&term);
          compared != nullptr && compared->op == BinaryOperator::kEqual) {
        tell(compared->a, compared->b);
        tell(compared->b, compared->a);
      } else if (const auto* negated = std::get_if<UnaryTerm>(&term);
                 negated != nullptr && negated->op == UnaryOperator::kNot) {
        tell(negated->a, terms_.Bool(false));
      } else {
        tell(relation, terms_.Bool(true));
      }
    }

    // The numbers the relations on each of those values alone leave it, as far
    // as they are known without trying any.
    std::map<LeafId, ValueSet> numbers;
    for (const auto& [leaf, bits] : told) {
      numbers.emplace(leaf, ValueSet::All(terms_.WidthOf(terms_.TermOf(leaf))));
    }
    for (const TermId relation : relations) {
      if (numbers.empty()) {
        break;
      }
      const auto only = facts_.OnlyLeafOf(relation);
      const auto of = only.has_value() ? numbers.find(*only) : numbers.end();
      if (of == numbers.end()) {
        continue;
      }
      if (const auto& holds = facts_.NumbersWhere(relation)) {
        of->second = of->second & *holds;
      }
    }

    LeafTerms out;
    for (const auto& [leaf, bits] : told) {
      if (numbers.at(leaf).CountUpTo(kMostTried) <= kMostTried) {
        continue;
      }
      std::vector<TermId> parts;
      std::uint32_t first = 0;
      const auto chosen_until = [&](std::uint32_t end) {
        if (first < end) {
          parts.push_back(terms_.TermOf(terms_.Leaf(end - first)));
        }
      };
      for (const auto& [at, number] : bits) {
        chosen_until(at);
        parts.push_back(number);
        first = at + terms_.WidthOf(number);
      }
      chosen_until(terms_.WidthOf(terms_.TermOf(leaf)));
      out.emplace(leaf, terms_.Join(parts));
    }
    return out;
  }

  // `roots` with each value `by` names replaced, each comparison stated as one
  // of each part, and what a held bit decides decided.
  auto StatedByParts(std::span<const TermId> roots, const LeafTerms& by)
      -> std::vector<TermId> {
    return terms_.Rewritten(roots, [&](TermId, TermId restated) {
      if (const auto* leaf = std::get_if<LeafTerm>(&terms_[restated])) {
        const auto replaced = by.find(leaf->leaf);
        return replaced == by.end() ? restated : replaced->second;
      }
      if (const auto* joined = std::get_if<BinaryTerm>(&terms_[restated]);
          joined != nullptr) {
        const auto [op, a, b] = *joined;
        if (op == BinaryOperator::kEqual) {
          return EqualByParts(a, b);
        }
        // Once values are asked for, a held bit decides either form of an
        // operation over single bits.
        const bool of_bits = terms_.WidthOf(restated) == 1;
        if (of_bits && op == BinaryOperator::kAnd) {
          return terms_.And(a, b);
        }
        if (of_bits && op == BinaryOperator::kOr) {
          return terms_.Or(a, b);
        }
        if (op == BinaryOperator::kAnd || op == BinaryOperator::kOr) {
          const bool deciding = op == BinaryOperator::kOr;
          if (terms_.ConstantOf(b).has_value()) {
            return Masked(a, b, deciding);
          }
          if (terms_.ConstantOf(a).has_value()) {
            return Masked(b, a, deciding);
          }
        }
      }
      if (const auto* all = std::get_if<AllDifferentTerm>(&terms_[restated])) {
        const std::span<const TermId> of = terms_.OperandsOf(*all);
        return AllDifferentByParts({of.begin(), of.end()});
      }
      if (const auto* of = std::get_if<UnaryTerm>(&terms_[restated]);
          of != nullptr && of->op == UnaryOperator::kAnyBit) {
        const TermId a = of->a;
        if (!WordsAreApart(a)) {
          return restated;
        }
        TermId any = terms_.Bool(false);
        ForEachWord(terms_.WidthOf(a), [&](std::uint32_t first, auto width) {
          any = terms_.Or(any, terms_.AnyBit(terms_.Slice(a, first, width)));
        });
        return any;
      }
      return restated;
    });
  }

  // `of` where the constant `mask` has no bit that is `deciding`, and that bit
  // where it has one: each run of bits alike a part.
  auto Masked(TermId of, TermId mask, bool deciding) -> TermId {
    const std::uint32_t width = terms_.WidthOf(of);
    const std::span<const std::uint64_t> constant = *terms_.ConstantOf(mask);
    const std::vector<std::uint64_t> words(constant.begin(), constant.end());
    const auto decided = [&](std::uint32_t bit) {
      return value::BitAt(std::span(words), bit) == deciding;
    };
    std::vector<TermId> parts;
    for (std::uint32_t first = 0; first < width;) {
      std::uint32_t end = first + 1;
      while (end < width && decided(end) == decided(first)) {
        ++end;
      }
      parts.push_back(
          decided(first) ? terms_.Slice(mask, first, end - first)
                         : terms_.Slice(of, first, end - first));
      first = end;
    }
    return terms_.Join(parts);
  }

  // Whether a word of `a` can be read without the rest, which no word of what
  // arithmetic gives can.
  auto WordsAreApart(TermId a) -> bool {
    if (terms_.WidthOf(a) <= kWordBits) {
      return true;
    }
    const TermId word = terms_.Slice(a, 0, kWordBits);
    const auto* slice = std::get_if<SliceTerm>(&terms_[word]);
    return slice == nullptr ||
           std::holds_alternative<LeafTerm>(terms_[slice->of]);
  }

  // Whether `a` and `b` are equal, asked of each part both are joined from and
  // of each word that is apart from the others, so that a value extended before
  // it is compared is compared itself, and a sum is compared once.
  auto EqualByParts(TermId a, TermId b) -> TermId {
    const std::uint32_t width = terms_.WidthOf(a);
    const std::uint32_t of_a = WidthOfLowPart(a);
    const std::uint32_t of_b = WidthOfLowPart(b);
    const std::uint32_t low = std::max(of_a, of_b);
    if (low != 0 &&
        (of_a == of_b || terms_.ConstantOf(of_a == 0 ? a : b).has_value())) {
      const TermId high_equal = EqualByParts(
          terms_.Slice(a, low, width - low), terms_.Slice(b, low, width - low));
      return terms_.And(
          high_equal,
          EqualByParts(terms_.Slice(a, 0, low), terms_.Slice(b, 0, low)));
    }
    if (!WordsAreApart(a) || !WordsAreApart(b)) {
      return terms_.Equal(a, b);
    }
    TermId equal = terms_.Bool(true);
    ForEachWord(width, [&](std::uint32_t first, auto of_word) {
      equal = terms_.And(
          equal, terms_.Equal(
                     terms_.Slice(a, first, of_word),
                     terms_.Slice(b, first, of_word)));
    });
    return equal;
  }

  // How wide the lower of the two parts `term` is joined from is, zero where it
  // is not joined.
  [[nodiscard]] auto WidthOfLowPart(TermId term) const -> std::uint32_t {
    const auto* joined = std::get_if<BinaryTerm>(&terms_[term]);
    return joined != nullptr && joined->op == BinaryOperator::kConcatenate
               ? terms_.WidthOf(joined->b)
               : 0;
  }

  // Whether `operands` all differ, asked without the parts every one of them
  // has the same bits in, so that multiples of a power of two that differ are
  // any numbers that do.
  auto AllDifferentByParts(std::vector<TermId> operands) -> TermId {
    while (true) {
      const std::uint32_t low = WidthOfLowPart(operands.front());
      if (low == 0 || !std::ranges::all_of(operands, [&](TermId term) {
            return WidthOfLowPart(term) == low;
          })) {
        break;
      }
      std::vector<TermId> lows;
      std::vector<TermId> highs;
      for (const TermId term : operands) {
        lows.push_back(terms_.Slice(term, 0, low));
        highs.push_back(terms_.Slice(term, low, terms_.WidthOf(term) - low));
      }
      const auto all_one = [](const std::vector<TermId>& parts) {
        return std::ranges::all_of(
            parts, [&](TermId part) { return part == parts.front(); });
      };
      if (all_one(lows)) {
        operands = std::move(highs);
      } else if (all_one(highs)) {
        operands = std::move(lows);
      } else {
        break;
      }
    }
    return terms_.AllDifferent(operands);
  }

  // Calls `visit` with the first bit and the width of each word of a value.
  template <class Visit>
  static void ForEachWord(std::uint32_t width, const Visit& visit) {
    for (std::uint32_t first = 0; first < width; first += kWordBits) {
      visit(first, std::min(width - first, kWordBits));
    }
  }

  // Adds what `term` is made of, a part of it that some operation gives being a
  // value of its own that `relations` state equal to it.
  void AddParts(
      TermId term, std::vector<AskedPart>& parts,
      std::vector<TermId>& relations) {
    const std::uint32_t width = terms_.WidthOf(term);
    if (const auto words = terms_.ConstantOf(term)) {
      ForEachWord(width, [&](std::uint32_t first, std::uint32_t of_word) {
        parts.push_back({.of = (*words)[first / kWordBits], .width = of_word});
      });
      return;
    }
    if (const auto* leaf = std::get_if<LeafTerm>(&terms_[term])) {
      asked_leaves_.push_back(leaf->leaf);
      parts.push_back({.of = leaf->leaf, .width = width});
      return;
    }
    if (const auto* joined = std::get_if<BinaryTerm>(&terms_[term]);
        joined != nullptr && joined->op == BinaryOperator::kConcatenate) {
      const TermId high = joined->a;
      AddParts(joined->b, parts, relations);
      AddParts(high, parts, relations);
      return;
    }
    ForEachWord(width, [&](std::uint32_t first, std::uint32_t of_word) {
      const LeafId leaf = terms_.Leaf(of_word);
      relations.push_back(terms_.Equal(
          terms_.TermOf(leaf), terms_.Slice(term, first, of_word)));
      asked_leaves_.push_back(leaf);
      parts.push_back({.of = leaf, .width = of_word});
    });
  }

  // Adds the relations whose conjunction all of `stated` together are, and
  // answers whether none of them is false.
  auto AddConjuncts(
      std::span<const TermId> stated, std::vector<TermId>& relations) -> bool {
    struct Stated {
      TermId term;
      bool holds;
    };
    std::vector<Stated> open;
    // Most that are taken apart are two.
    open.reserve(stated.size() + 1);
    relations.reserve(relations.size() + stated.size());
    for (const TermId term : stated | std::views::reverse) {
      open.push_back({.term = term, .holds = true});
    }
    while (!open.empty()) {
      const auto [term, holds] = open.back();
      open.pop_back();
      if (terms_.IsHeld(term, holds)) {
        continue;
      }
      if (terms_.IsHeld(term, !holds)) {
        return false;
      }
      if (const auto* of = std::get_if<UnaryTerm>(&terms_[term]);
          of != nullptr && of->op == UnaryOperator::kNot) {
        open.push_back({.term = of->a, .holds = !holds});
        continue;
      }
      const auto* joined = std::get_if<BinaryTerm>(&terms_[term]);
      const BinaryOperator conjunction =
          holds ? BinaryOperator::kLogicalAnd : BinaryOperator::kLogicalOr;
      if (joined != nullptr && joined->op == conjunction) {
        const auto [op, a, b] = *joined;
        open.push_back({.term = b, .holds = holds});
        open.push_back({.term = a, .holds = holds});
        continue;
      }
      const std::vector<TermId> differ =
          holds ? PartsOfAllDifferent(term) : std::vector<TermId>{};
      if (!differ.empty()) {
        for (const TermId part : differ) {
          open.push_back({.term = part, .holds = true});
        }
        continue;
      }
      relations.push_back(holds ? term : terms_.Not(term));
    }
    return true;
  }

  // What `term`, where it says that terms some of which are held all differ, is
  // the conjunction of: that each of the others is none of those numbers, and
  // that the others all differ. None where it says something else.
  auto PartsOfAllDifferent(TermId term) -> std::vector<TermId> {
    const auto* all = std::get_if<AllDifferentTerm>(&terms_[term]);
    if (all == nullptr) {
      return {};
    }
    std::vector<TermId> held;
    std::vector<TermId> open;
    for (const TermId operand : terms_.OperandsOf(*all)) {
      (terms_.ConstantOf(operand).has_value() ? held : open).push_back(operand);
    }
    if (held.empty()) {
      return {};
    }
    std::vector<TermId> parts{terms_.AllDifferent(open)};
    const std::uint32_t width = terms_.WidthOf(held.front());
    if (width > kWordBits) {
      for (const TermId of : open) {
        for (const TermId number : held) {
          parts.push_back(terms_.Not(EqualByParts(of, number)));
        }
      }
      return parts;
    }
    std::vector<ValueRange> numbers;
    for (const TermId of : held) {
      const std::uint64_t number = terms_.ConstantOf(of)->front();
      numbers.push_back({.low = number, .high = number});
    }
    const ValueSet left = ValueSet(std::move(numbers)).Complement(width);
    for (const TermId of : open) {
      parts.push_back(terms_.IsAmong(of, left));
    }
    return parts;
  }

  [[nodiscard]] auto IsAsked(LeafId leaf) const -> bool {
    return is_asked_[leaf.at];
  }

  // `relations` where every value of `component` that is one number is that
  // number, and each condition on one value, or comparison of two, that what
  // they may be decides is decided.
  auto Restated(
      const Component& component, std::span<const TermId> relations,
      const std::vector<bool>& changed) -> std::vector<TermId> {
    std::unordered_map<std::uint32_t, bool> decided;
    const auto domain_of = [&](LeafId leaf) -> const ValueSet& {
      return component.DomainOf(leaf);
    };
    const auto is_changed = [&](LeafId leaf) {
      return changed[component.PlaceOf(leaf)];
    };
    for (const TermId relation : relations) {
      const RelationShape& shape = facts_.ShapeOf(relation);
      for (const auto& [condition, leaf] : shape.on_one) {
        if (!is_changed(leaf)) {
          continue;
        }
        const std::optional<ValueSet>& holds = facts_.NumbersWhere(condition);
        if (!holds.has_value()) {
          continue;
        }
        const ValueSet& domain = domain_of(leaf);
        const ValueSet where_true = domain & *holds;
        if (where_true.Empty()) {
          decided.emplace(condition.at, false);
        } else if (where_true == domain) {
          decided.emplace(condition.at, true);
        }
      }
      for (const auto& [comparison, a, b] : shape.pairs) {
        if ((is_changed(a) || is_changed(b)) &&
            (domain_of(a) & domain_of(b)).Empty()) {
          decided.emplace(comparison.at, false);
        }
      }
    }
    return terms_.Rewritten(relations, [&](TermId was, TermId restated) {
      if (const auto found = decided.find(was.at); found != decided.end()) {
        return terms_.Bool(found->second);
      }
      if (const auto* leaf = std::get_if<LeafTerm>(&terms_[was])) {
        const ValueSet& domain = domain_of(leaf->leaf);
        if (domain.Single()) {
          return terms_.Number(domain.Least(), terms_.WidthOf(was));
        }
      }
      return restated;
    });
  }

  // Narrows the values of `component` by what is asked of each alone and by the
  // bounds of the sums they stand in, starting from those `changed` names by
  // their places, until neither takes anything from one, and takes out those
  // another tells and those left one number, adding the ones asked for to
  // `product`. Answers whether a solution may be left.
  auto Settle(
      Component& component, std::vector<bool> changed, ProductOfParts& product)
      -> bool {
    while (std::ranges::contains(changed, true)) {
      if (!NarrowAll(component, changed) ||
          !TakeOutTold(component, changed, product)) {
        return false;
      }
    }
    Component left{
        .leaves = {},
        .domains = {},
        .relations = std::move(component.relations)};
    for (std::size_t i = 0; i < component.leaves.size(); ++i) {
      const LeafId leaf = component.leaves[i];
      ValueSet& domain = component.domains[i];
      if (!domain.Single()) {
        left.leaves.push_back(leaf);
        left.domains.push_back(std::move(domain));
      } else if (IsAsked(leaf)) {
        product.fixed.emplace_back(leaf, domain.Least());
      }
    }
    component = std::move(left);
    return true;
  }

  // Takes the values out of `component` that an equality puts a number away
  // from another, which then stands for both, `changed` then naming those whose
  // relations are new. Answers whether a solution may be left.
  auto TakeOutTold(
      Component& component, std::vector<bool>& changed, ProductOfParts& product)
      -> bool {
    ValueOffsets offsets;
    std::vector<TermId> others;
    for (const TermId relation : component.relations) {
      const auto* compared = std::get_if<BinaryTerm>(&terms_[relation]);
      const auto equality =
          compared != nullptr && compared->op == BinaryOperator::kEqual &&
                  facts_.ShapeOf(relation).leaves.size() == 2
              ? LinearRelationOf(terms_, facts_, component, relation)
              : std::nullopt;
      if (!equality.has_value() || !ValueOffsets::IsOffset(*equality)) {
        others.push_back(relation);
        continue;
      }
      switch (
          offsets.Join(*equality, [&](LeafId leaf) { return IsAsked(leaf); })) {
        case ValueOffsets::Joined::kJoined:
          break;
        case ValueOffsets::Joined::kCannotHold:
          return false;
        case ValueOffsets::Joined::kStands:
          others.push_back(relation);
          break;
      }
    }
    if (offsets.Empty()) {
      return true;
    }
    LeafTerms by;
    for (const ValueAtOffset& told : offsets.Told()) {
      const std::uint32_t width = terms_.WidthOf(terms_.TermOf(told.leaf));
      by.emplace(
          told.leaf, terms_.Binary(
                         BinaryOperator::kAdd,
                         terms_.Slice(terms_.TermOf(told.from), 0, width),
                         terms_.Number(told.plus, width)));
      if (IsAsked(told.leaf)) {
        product.told.emplace_back(told, width);
      }
    }
    SubstituteEach(others, by);
    Component left;
    changed.clear();
    for (std::size_t i = 0; i < component.leaves.size(); ++i) {
      const LeafId leaf = component.leaves[i];
      if (by.contains(leaf)) {
        continue;
      }
      auto numbers = offsets.NumbersOf(leaf);
      changed.push_back(numbers.has_value());
      left.leaves.push_back(leaf);
      left.domains.push_back(
          numbers.has_value() ? *std::move(numbers)
                              : std::move(component.domains[i]));
    }
    if (!AddConjuncts(others, left.relations)) {
      return false;
    }
    component = std::move(left);
    return true;
  }

  // Restates each of `relations` that says values all differ by the parts of
  // them whose numbers meet, straight or through others: two that have no
  // number in common differ whatever is said of them.
  void KeepDifferingThatMeet(
      const Component& component, std::vector<TermId>& relations) {
    std::vector<TermId> parts;
    std::erase_if(relations, [&](TermId relation) {
      const auto* leaves = facts_.OnlySaysAllDiffer(relation);
      return leaves != nullptr && AddPartsThatMeet(component, *leaves, parts);
    });
    std::ranges::copy(parts, std::back_inserter(relations));
  }

  // Adds to `parts` that `leaves` differ, asked of each part of them that meets
  // by itself. Answers false, adding nothing, where all of them meet.
  auto AddPartsThatMeet(
      const Component& component, const std::vector<LeafId>& leaves,
      std::vector<TermId>& parts) -> bool {
    struct Held {
      ValueRange numbers;
      std::uint32_t by = 0;
    };
    std::vector<Held> ranges;
    for (std::uint32_t i = 0; i < leaves.size(); ++i) {
      for (const ValueRange& range : component.DomainOf(leaves[i]).Ranges()) {
        ranges.push_back({.numbers = range, .by = i});
      }
    }
    std::ranges::sort(
        ranges, {}, [](const Held& held) { return held.numbers.low; });
    EquivalenceClasses meeting(static_cast<std::uint32_t>(leaves.size()));
    // Of the ranges gone through, the one that goes on the furthest.
    Held furthest = ranges.front();
    for (const Held& held : ranges) {
      if (held.numbers.low <= furthest.numbers.high) {
        meeting.Join(held.by, furthest.by);
      }
      if (held.numbers.high > furthest.numbers.high) {
        furthest = held;
      }
    }
    std::map<std::uint32_t, std::vector<TermId>> meet;
    for (std::uint32_t i = 0; i < leaves.size(); ++i) {
      meet[meeting.LeaderOf(i)].push_back(terms_.TermOf(leaves[i]));
    }
    if (meet.size() == 1) {
      return false;
    }
    for (const std::vector<TermId>& part : meet | std::views::values) {
      if (part.size() > 1) {
        parts.push_back(terms_.AllDifferent(part));
      }
    }
    return true;
  }

  // Narrows the values of `component` until nothing asked of one alone and no
  // bound of a sum takes anything from one, leaving `changed` naming none.
  // Answers whether a solution may be left.
  auto NarrowAll(Component& component, std::vector<bool>& changed) -> bool {
    for (int round = 0; std::ranges::contains(changed, true); ++round) {
      std::vector<TermId> kept;
      std::vector<TermId> affected;
      affected.reserve(component.relations.size());
      for (const TermId relation : component.relations) {
        const bool reads_changed = std::ranges::any_of(
            facts_.ShapeOf(relation).leaves,
            [&](LeafId leaf) { return changed[component.PlaceOf(leaf)]; });
        (reads_changed ? affected : kept).push_back(relation);
      }
      std::vector<TermId> restated;
      if (!AddConjuncts(Restated(component, affected, changed), restated)) {
        return false;
      }
      KeepDifferingThatMeet(component, restated);
      std::ranges::sort(restated, {}, &TermId::at);
      const auto repeated = std::ranges::unique(restated);
      restated.erase(repeated.begin(), repeated.end());
      changed.assign(changed.size(), false);
      for (const TermId relation : restated) {
        switch (
            Narrow(component, relation, round < kMostRoundsOfBounds, changed)) {
          case Outcome::kCannotHold:
            return false;
          case Outcome::kHolds:
            break;
          case Outcome::kStands:
            kept.push_back(relation);
            break;
        }
      }
      std::ranges::sort(kept, {}, &TermId::at);
      const auto same = std::ranges::unique(kept);
      kept.erase(same.begin(), same.end());
      component.relations = std::move(kept);
    }
    return true;
  }

  // What is known of a relation once the values it reads are narrowed by it.
  enum class Outcome : std::uint8_t { kCannotHold, kHolds, kStands };

  auto Narrow(
      Component& component, TermId relation, bool by_bounds,
      std::vector<bool>& changed) -> Outcome {
    if (const auto only = facts_.OnlyLeafOf(relation)) {
      if (const auto& holds = facts_.NumbersWhere(relation)) {
        return KeepOnly(component, *only, *holds, changed)
                   ? Outcome::kHolds
                   : Outcome::kCannotHold;
      }
      const ValueSet& domain = component.DomainOf(*only);
      if (domain.CountUpTo(kMostTried) <= kMostTried) {
        return KeepOnly(
                   component, *only,
                   facts_.NumbersTried(relation, *only, domain), changed)
                   ? Outcome::kHolds
                   : Outcome::kCannotHold;
      }
    }
    // While each of some values may be several numbers, that they differ takes
    // none from any.
    if (!by_bounds || facts_.OnlySaysTwoDiffer(relation) ||
        std::holds_alternative<AllDifferentTerm>(terms_[relation])) {
      return Outcome::kStands;
    }
    const auto linear = LinearRelationOf(terms_, facts_, component, relation);
    return linear.has_value() ? NarrowByBounds(component, *linear, changed)
                              : Outcome::kStands;
  }

  static auto NarrowByBounds(
      Component& component, const LinearRelation& relation,
      std::vector<bool>& changed) -> Outcome {
    const BoundsOfSum bounds = BoundsOf(relation);
    if (!bounds.possible) {
      return Outcome::kCannotHold;
    }
    if (bounds.certain) {
      return Outcome::kHolds;
    }
    for (const auto& [leaf, numbers] : bounds.narrowed) {
      if (!KeepOnly(component, leaf, numbers, changed)) {
        return Outcome::kCannotHold;
      }
    }
    return Outcome::kStands;
  }

  // Leaves `leaf` only those of `numbers`, `changed` then naming it where that
  // takes something from it. Answers whether it has any left.
  static auto KeepOnly(
      Component& component, LeafId leaf, const ValueSet& numbers,
      std::vector<bool>& changed) -> bool {
    const std::size_t place = component.PlaceOf(leaf);
    ValueSet& domain = component.domains[place];
    ValueSet left = domain & numbers;
    if (left != domain) {
      domain = std::move(left);
      changed[place] = true;
    }
    return !domain.Empty();
  }

  // The parts of `all`, narrowed, that no relation ties to each other, without
  // the values that need only exist and are sure to; none where a part has no
  // solution. What is left one number, or told by another, goes to `product`.
  auto PartsOf(Component all, ProductOfParts& product)
      -> std::optional<std::vector<Component>> {
    std::vector<bool> every(all.leaves.size(), true);
    if (!Settle(all, std::move(every), product)) {
      return std::nullopt;
    }
    std::vector<Component> out;
    for (Component& part : Split(std::move(all))) {
      const auto is_asked = [&](LeafId leaf) { return IsAsked(leaf); };
      if (std::ranges::any_of(part.leaves, is_asked) &&
          !std::ranges::all_of(part.leaves, is_asked)) {
        std::vector<bool> changed(part.leaves.size(), false);
        if (!NarrowAskedByPairs(part, changed) ||
            !Settle(part, std::move(changed), product)) {
          return std::nullopt;
        }
        LeaveOutUnasked(part);
      }
      std::ranges::move(Split(std::move(part)), std::back_inserter(out));
    }
    return out;
  }

  // Narrows each value asked for by what every two relations over it and one
  // other that is not say of it alone: that `b` is at least half of `a` and
  // comes to at most three hundred with it leaves `a` two hundred at most.
  // Answers whether a solution may be left.
  auto NarrowAskedByPairs(Component& component, std::vector<bool>& changed)
      -> bool {
    // By the value asked for, and then the other.
    std::map<std::pair<LeafId, LeafId>, std::vector<LinearRelation>> of_pairs;
    for (const TermId relation : component.relations) {
      const std::vector<LeafId>& leaves = facts_.ShapeOf(relation).leaves;
      if (leaves.size() != 2 ||
          IsAsked(leaves.front()) == IsAsked(leaves.back())) {
        continue;
      }
      const std::pair pair = IsAsked(leaves.front())
                                 ? std::pair(leaves.front(), leaves.back())
                                 : std::pair(leaves.back(), leaves.front());
      if (auto linear = LinearRelationOf(terms_, facts_, component, relation)) {
        of_pairs[pair].push_back(*std::move(linear));
      }
    }
    for (const auto& [pair, relations] : of_pairs) {
      for (std::size_t i = 0; i < relations.size(); ++i) {
        for (std::size_t j = 0; j < i; ++j) {
          ++spent_;
          const auto alone =
              WithoutValue(relations[i], relations[j], pair.second);
          if (alone.has_value() && NarrowByBounds(component, *alone, changed) ==
                                       Outcome::kCannotHold) {
            return false;
          }
        }
      }
    }
    return true;
  }

  // Takes the values not asked for out of `component`, with the relations that
  // read them, where one choice of them all is found that makes those hold
  // whatever numbers the ones asked for are. What a relation adds up is one of
  // a range for all of those numbers where it is for the ones that add the
  // least and the ones that add the greatest, so it is those the choice is
  // looked for beside. Where none is found, nothing is known.
  void LeaveOutUnasked(Component& component) {
    const auto is_asked = [&](LeafId leaf) { return IsAsked(leaf); };
    std::vector<TermId> kept;
    std::vector<TermId> must_hold;
    for (const TermId relation : component.relations) {
      const std::vector<LeafId>& leaves = facts_.ShapeOf(relation).leaves;
      if (std::ranges::all_of(leaves, is_asked)) {
        kept.push_back(relation);
        continue;
      }
      if (std::ranges::none_of(leaves, is_asked)) {
        must_hold.push_back(relation);
        continue;
      }
      const auto linear = LinearRelationOf(terms_, facts_, component, relation);
      if (!linear.has_value() || linear->sums.size() != 1) {
        return;
      }
      for (const bool greatest : {false, true}) {
        LeafTerms by;
        // One that adds nothing may be any number.
        for (const LeafId leaf : leaves | std::views::filter(is_asked)) {
          by.emplace(
              leaf, terms_.Number(
                        component.DomainOf(leaf).Least(),
                        terms_.WidthOf(terms_.TermOf(leaf))));
        }
        for (const Addend& addend : linear->addends) {
          if (IsAsked(addend.leaf)) {
            by.insert_or_assign(
                addend.leaf,
                terms_.Number(addend.NumberAdding(greatest), addend.width));
          }
        }
        TermId* const place = &must_hold.emplace_back(relation);
        terms_.Substitute(std::span(&place, 1), by);
      }
    }

    Component asked;
    Component others;
    for (std::size_t i = 0; i < component.leaves.size(); ++i) {
      Component& of = IsAsked(component.leaves[i]) ? asked : others;
      of.leaves.push_back(component.leaves[i]);
      of.domains.push_back(component.domains[i]);
    }
    std::size_t tries = TriesFor(others);
    std::vector<bool> every(others.leaves.size(), true);
    NumbersFound found;
    if (!AddConjuncts(must_hold, others.relations) ||
        !SearchChanged(std::move(others), std::move(every), tries, found)
             .value_or(false)) {
      return;
    }
    asked.relations = std::move(kept);
    component = std::move(asked);
  }

  // `component` as components no relation ties to each other, by their least
  // values.
  auto Split(Component component) -> std::vector<Component> {
    EquivalenceClasses tied(
        static_cast<std::uint32_t>(component.leaves.size()));
    const auto place_of = [&](LeafId leaf) {
      return static_cast<std::uint32_t>(component.PlaceOf(leaf));
    };
    for (const TermId relation : component.relations) {
      const std::vector<LeafId>& leaves = facts_.ShapeOf(relation).leaves;
      for (const LeafId leaf : leaves) {
        tied.Join(place_of(leaves.front()), place_of(leaf));
      }
    }
    std::map<std::uint32_t, Component> parts;
    for (std::uint32_t place = 0; place < component.leaves.size(); ++place) {
      Component& part = parts[tied.LeaderOf(place)];
      part.leaves.push_back(component.leaves[place]);
      part.domains.push_back(std::move(component.domains[place]));
    }
    for (const TermId relation : component.relations) {
      const LeafId leaf = facts_.ShapeOf(relation).leaves.front();
      parts.at(tied.LeaderOf(place_of(leaf))).relations.push_back(relation);
    }
    std::vector<Component> out;
    out.reserve(parts.size());
    for (Component& part : parts | std::views::values) {
      out.push_back(std::move(part));
    }
    return out;
  }

  // How a component is being counted: how many of its bits were left when a
  // diagram of it was last tried, none where none was, and how many values are
  // fixed around it.
  struct Progress {
    std::optional<std::uint64_t> bits_when_tried;
    int depth = 0;
  };

  // What the call has spent of its work by now, all that was done here with it.
  // What a step takes is read off this alone, since what was done before the
  // step and not yet spent would be taken for the step's.
  [[nodiscard]] auto SpentOfTheCall() -> std::size_t {
    SpendDone();
    return work_->Spent();
  }
  // What was done here and is not yet spent of the call's work.
  [[nodiscard]] auto DoneHere() const -> std::size_t {
    return spent_ + (terms_.Visited() - visited_before_);
  }
  // What the part being counted has cost within the budget it is counted within
  // now, and what is left of that.
  [[nodiscard]] auto Spent() const -> std::size_t {
    return DoneHere() + (work_->Spent() - work_before_);
  }
  [[nodiscard]] auto Left() const -> std::size_t {
    const std::size_t budget = nodes_ * kVisitsToANode;
    return budget - std::min(budget, Spent());
  }
  // The same as counts by number spend it.
  [[nodiscard]] auto LeftToCount() const -> CountingBudget {
    return {
        .kept = Left() * kBytesToAVisit / sizeof(std::uint64_t),
        .read = Left() * kWordsReadToAVisit};
  }

  // What copying `component` once and reading it whole costs.
  auto SizeOf(const Component& component) -> std::size_t {
    std::size_t size = component.leaves.size();
    for (const TermId relation : component.relations) {
      size += facts_.ShapeOf(relation).leaves.size();
    }
    return size;
  }

  // Adds the solutions of `all` to `out`, which has no product where there are
  // none.
  void AddSolutions(
      Component all, const PartAnswers* parts, CountedProblem& out) {
    const std::size_t begun_at = SpentOfTheCall();
    ProductOfParts product;
    std::vector<AnsweredPart> answered;
    auto all_parts = PartsOf(std::move(all), product);
    if (!all_parts.has_value()) {
      return;
    }
    KnownParts known;
    for (Component& part : *all_parts) {
      if (AddFree(part, product)) {
        continue;
      }
      if (parts != nullptr) {
        answered.push_back(AnswerOf(part, *parts, begun_at, known));
        if (answered.back().solutions->Empty()) {
          return;
        }
        continue;
      }
      DrawablePart found = DistributionOf(part);
      const std::optional<Natural>& count = components_[found.node].count;
      if (count.has_value() && count->IsZero()) {
        return;
      }
      product.parts.push_back(std::move(found));
    }
    out.product = std::move(product);
    out.answered = std::move(answered);
  }

  // The parts of the problem answered so far, by what they say.
  using KnownParts = std::unordered_map<
      ConditionedTerms, std::shared_ptr<const CountedSolutions>,
      ConditionedTerms::Hash>;

  // What a part of the problem may plan on, the first of them having been begun
  // at `begun_at`: once those before it have taken half of what the question
  // plans on, little, so that every part is come to.
  auto BudgetOfNextPart(std::size_t begun_at) -> QuestionBudget {
    if (SpentOfTheCall() - begun_at <= budget_.work / 2) {
      return budget_;
    }
    return {
        .nodes = std::min(kFirstNodes, budget_.nodes),
        .work = budget_.work / kShareLate};
  }

  // What `answers` gives for `part`, stated by itself: its relations, then what
  // each value may be, and then the values asked for.
  auto AnswerOf(
      const Component& part, const PartAnswers& answers, std::size_t begun_at,
      KnownParts& known) -> AnsweredPart {
    std::vector<TermId> roots = part.relations;
    std::vector<TermId> values;
    std::vector<LeafId> asked;
    for (std::size_t i = 0; i < part.leaves.size(); ++i) {
      const TermId value = terms_.TermOf(part.leaves[i]);
      if (part.domains[i] != ValueSet::All(terms_.WidthOf(value))) {
        roots.push_back(terms_.IsAmong(value, part.domains[i]));
      }
      if (IsAsked(part.leaves[i])) {
        values.push_back(value);
        asked.push_back(part.leaves[i]);
      }
    }
    const std::size_t conditions = roots.size();
    roots.insert(roots.end(), values.begin(), values.end());
    ConditionedTerms stated{
        .text = terms_.Numbered(roots), .conditions = conditions};
    spent_ += 1 + stated.text.list.terms.size();
    const auto [found, added] = known.try_emplace(std::move(stated));
    if (added) {
      found->second = answers(found->first, BudgetOfNextPart(begun_at));
    }
    return {.solutions = found->second, .asked = std::move(asked)};
  }

  // A budget of `nodes`, no larger than `most`.
  static auto BudgetWithin(const QuestionBudget& most, std::size_t nodes)
      -> QuestionBudget {
    return {
        .nodes = std::min(nodes, most.nodes),
        .work = std::min(nodes * kWorkToANodeOfARound, most.work)};
  }

  // The budgets a part that may plan on `most` is worked out within, in turn,
  // the last of them `most` itself.
  static auto RoundsWithin(const QuestionBudget& most)
      -> std::vector<QuestionBudget> {
    std::vector<QuestionBudget> rounds;
    for (std::size_t nodes = kFirstNodes; nodes < most.nodes;
         nodes *= kTimesMoreNodes) {
      rounds.push_back(BudgetWithin(most, nodes));
    }
    rounds.push_back(most);
    return rounds;
  }

  // The solutions of a part of the problem, each as likely as any other where
  // the budget of the question allows. What a way that does not answer it made
  // is let go of, since what is left here is kept with the answer.
  auto DistributionOf(const Component& part) -> DrawablePart {
    BeginWithin(budget_.nodes / kShareToTree);
    if (auto tree = TreeOf(part, AskedOf(part))) {
      return {.node = Add(*std::move(tree)), .named = std::nullopt};
    }
    BitsOfComponent bits = BitsOfValues(part);
    const std::size_t first = components_.size();
    const std::vector<QuestionBudget> rounds = RoundsWithin(budget_);
    if (auto checked = DrawnAndChecked(
            part, bits, BudgetWithin(budget_, kNodesBeforeCounting),
            rounds.front())) {
      return *std::move(checked);
    }
    Forget(first);
    for (std::size_t i = 0; i < rounds.size(); ++i) {
      if (auto counted = CountWithin(rounds[i].nodes, part)) {
        return *std::move(counted);
      }
      Forget(first);
      const auto following =
          i + 1 < rounds.size() ? std::optional(rounds[i + 1]) : std::nullopt;
      if (auto checked = DrawnAndChecked(part, bits, rounds[i], following)) {
        return *std::move(checked);
      }
      Forget(first);
    }
    if (auto drawn = DrawnOverBits(bits)) {
      return *std::move(drawn);
    }
    return Walked(part, std::move(bits));
  }

  // The solutions of a part of the problem, counted within what `nodes` allows;
  // none where that is too little.
  auto CountWithin(std::size_t nodes, const Component& part)
      -> std::optional<DrawablePart> {
    BeginWithin(nodes);
    return CountComponent(part, Progress{});
  }
  void BeginWithin(std::size_t nodes) {
    nodes_ = nodes;
    work_before_ = SpentOfTheCall();
    spent_in_vain_ = 0;
  }

  // Lets go of the components from `first` on, which nothing drawn names.
  void Forget(std::size_t first) {
    components_.erase(
        components_.begin() + static_cast<std::ptrdiff_t>(first),
        components_.end());
    std::erase_if(
        known_, [&](const auto& entry) { return entry.second >= first; });
  }

  // The same of those a draw of `covering` does not come to. What is left stays
  // where it is, since others name it by its place.
  void ForgetUnused(const Covering& covering, std::size_t first) {
    std::vector<bool> used(components_.size(), false);
    const auto use = [&](const ProductOfParts& product) {
      for (const DrawablePart& part : product.parts) {
        used[part.node] = true;
      }
    };
    const auto use_covering = [&](const Covering& of) {
      std::visit(
          Overloaded{
              use, [](const ValuesBySlacks&) {}, [](const WeighedTotals&) {}},
          of);
    };
    use_covering(covering);
    // A component is made after those it is drawn by.
    for (std::size_t i = components_.size(); i-- > first;) {
      if (!used[i]) {
        components_[i] = {
            .count = std::nullopt,
            .numbers = {},
            .sorts = {},
            .drawn_by = NothingDrawn{}};
      }
      std::visit(
          Overloaded{
              [&](const FixedValue& of) {
                for (const Branch& branch : of.branches) {
                  use(branch.rest);
                }
              },
              [&](const CheckedDraws& of) { use_covering(of.covering); },
              [](const NothingDrawn&) {}, [](const RelationTree&) {},
              [](const DrawnBits&) {}, [](const BlockedWalk&) {}},
          components_[i].drawn_by);
    }
    std::erase_if(known_, [&](const auto& entry) {
      return entry.second >= first && !used[entry.second];
    });
  }

  // Adds `part` to `product` where no relation asks anything of it, answering
  // whether none does.
  auto AddFree(Component& part, ProductOfParts& product) const -> bool {
    if (!part.relations.empty()) {
      return false;
    }
    for (std::size_t i = 0; i < part.leaves.size(); ++i) {
      if (IsAsked(part.leaves[i])) {
        product.free.emplace_back(part.leaves[i], std::move(part.domains[i]));
      }
    }
    return true;
  }

  // The solutions of `component`, whose value at `fixed_place` was just fixed;
  // none where counting them costs too much.
  auto CountFixed(Component component, std::size_t fixed_place, Progress so_far)
      -> std::optional<CountedProduct> {
    if (Left() == 0) {
      return std::nullopt;
    }
    spent_ += 1 + (SizeOf(component) / kCopiesToAVisit);
    CountedProduct out;
    std::vector<bool> changed(component.leaves.size(), false);
    changed[fixed_place] = true;
    if (!Settle(component, std::move(changed), out.product)) {
      out.count = Natural{};
      return out;
    }
    return CountParts(std::move(component), so_far, std::move(out));
  }

  // The solutions of `component`, each part of it counted alone, times those
  // `out` holds already.
  auto CountParts(Component component, Progress so_far, CountedProduct out)
      -> std::optional<CountedProduct> {
    for (Component& part : Split(std::move(component))) {
      if (AddFree(part, out.product)) {
        continue;
      }
      auto counted = CountComponent(part, so_far);
      if (!counted.has_value()) {
        return std::nullopt;
      }
      out.count = out.count * *components_[counted->node].count;
      if (out.count.IsZero()) {
        return out;
      }
      out.product.parts.push_back(*std::move(counted));
    }
    for (const auto& [leaf, numbers] : out.product.free) {
      out.count = out.count * numbers.Count();
    }
    return out;
  }

  auto Add(DrawableComponent component) -> NodeIndex {
    components_.push_back(std::move(component));
    return static_cast<NodeIndex>(components_.size() - 1);
  }

  // Whether each value of `component` is asked for.
  auto AskedOf(const Component& component) -> std::vector<bool> {
    std::vector<bool> asked;
    asked.reserve(component.leaves.size());
    for (const LeafId leaf : component.leaves) {
      asked.push_back(IsAsked(leaf));
    }
    return asked;
  }

  // The solutions of a component; none where counting them costs too much.
  auto CountComponent(const Component& component, Progress so_far)
      -> std::optional<DrawablePart> {
    const std::vector<bool> asked = AskedOf(component);
    ComponentKey key = KeyOf(facts_, component, asked);
    if (const auto known = known_.find(key.words); known != known_.end()) {
      const NodeIndex node = known->second;
      if (components_[node].numbers == key.numbers) {
        return DrawablePart{.node = node, .named = std::nullopt};
      }
      return DrawablePart{.node = node, .named = std::move(key.numbers)};
    }
    if (Left() == 0 || so_far.depth > kDeepest) {
      return std::nullopt;
    }
    auto counted = CountUnknown(component, asked, key, so_far);
    if (!counted.has_value()) {
      return std::nullopt;
    }
    for (std::size_t i = 0; i < component.leaves.size(); ++i) {
      if (key.sort_of[i].has_value()) {
        counted->sorts.emplace_back(component.leaves[i], *key.sort_of[i]);
      }
    }
    counted->numbers = std::move(key.numbers);
    spent_ += 1 + (BytesOf(*counted) / kBytesToAVisit);
    const NodeIndex node = Add(*std::move(counted));
    known_.emplace(std::move(key.words), node);
    return DrawablePart{.node = node, .named = std::nullopt};
  }

  auto CountUnknown(
      const Component& component, const std::vector<bool>& asked,
      const ComponentKey& key, Progress so_far)
      -> std::optional<DrawableComponent> {
    if (!std::ranges::contains(asked, true)) {
      return DrawableComponent{
          .count = Natural{CanHold(component) ? 1U : 0U},
          .numbers = {},
          .sorts = {},
          .drawn_by = NothingDrawn{}};
    }
    if (auto tree = TreeOf(component, asked)) {
      return tree;
    }
    std::uint64_t bits = 0;
    for (const ValueSet& domain : component.domains) {
      bits += domain.CountBits();
    }
    // Where values are only compared with each other, numbers nothing tells
    // apart are counted together, while a diagram keeps every set of those
    // taken apart. So no diagram is tried of them before a larger budget is.
    const bool only_compared = std::ranges::all_of(
        key.sort_of,
        [](const std::optional<Sort>& sort) { return sort.has_value(); });
    if (only_compared && nodes_ <= kFirstNodes && nodes_ < budget_.nodes) {
      return CountByFixing(component, asked, key, so_far);
    }
    if (!so_far.bits_when_tried.has_value()) {
      if (auto diagram = DiagramOf(component, nodes_)) {
        return diagram;
      }
      so_far.bits_when_tried = bits;
    } else if (
        // Tried again only once a quarter of what was left to choose is gone,
        // and while the diagrams that did not fit are a small part of what the
        // count has cost.
        const std::size_t nodes = std::min(nodes_, kMostNodesLater);
        bits <= *so_far.bits_when_tried / 4 * 3 &&
        (kMostInVain * spent_in_vain_) + nodes <= Spent()) {
      if (auto diagram = DiagramOf(component, nodes)) {
        return diagram;
      }
      so_far.bits_when_tried = bits;
    }
    return CountByFixing(component, asked, key, so_far);
  }

  auto TreeOf(const Component& component, const std::vector<bool>& asked)
      -> std::optional<DrawableComponent> {
    CountingBudget budget = LeftToCount();
    const std::size_t to_read = budget.read;
    auto tree = RelationTree::Of(terms_, facts_, component, asked, budget);
    spent_ += (to_read - budget.read) / kWordsReadToAVisit;
    if (!tree.has_value()) {
      return std::nullopt;
    }
    Natural count = tree->Count();
    return DrawableComponent{
        .count = std::move(count),
        .numbers = {},
        .sorts = {},
        .drawn_by = *std::move(tree)};
  }

  // The bits of a component: what holds in it, its relations first and then
  // what each value may be; all of that at once; and the inputs of the values
  // asked for.
  struct BitsOfComponent {
    ConstraintCircuit circuit;
    std::vector<CircuitLiteral> conditions;
    CircuitLiteral condition = kTrueLiteral;
    std::vector<std::uint32_t> inputs;
    std::vector<LeafOfBits> asked;
  };

  auto BitsOfValues(const Component& component) -> BitsOfComponent {
    // The values come first, so that each is numbered by its place.
    const std::size_t leaves = component.leaves.size();
    std::vector<TermId> roots;
    std::vector<LeafBits> written;
    for (std::size_t i = 0; i < leaves; ++i) {
      const TermId value = terms_.TermOf(component.leaves[i]);
      roots.push_back(value);
      written.push_back(
          FewestBits(component.domains[i], terms_.WidthOf(value)));
    }
    roots.insert(
        roots.end(), component.relations.begin(), component.relations.end());
    for (std::size_t i = 0; i < leaves; ++i) {
      if (component.domains[i] != ValueSet::All(terms_.WidthOf(roots[i]))) {
        roots.push_back(terms_.IsAmong(roots[i], component.domains[i]));
      }
    }
    BitsOfComponent out;
    const NumberedTerms numbered = terms_.Numbered(roots);
    const std::vector<CircuitBits> bits =
        BitsOf(numbered.list, out.circuit, written, *work_);
    const auto bits_of = [&](std::size_t root) -> const CircuitBits& {
      return bits[numbered.roots[root].at];
    };
    for (std::size_t i = 0; i < leaves; ++i) {
      if (!IsAsked(component.leaves[i])) {
        continue;
      }
      out.asked.push_back(
          {.leaf = component.leaves[i],
           .width = terms_.WidthOf(roots[i]),
           .bits = written[i]});
      for (const CircuitLiteral bit :
           bits_of(i) | std::views::take(written[i].chosen)) {
        out.inputs.push_back(out.circuit.InputIndex(bit.Node()));
      }
    }
    for (std::size_t i = leaves; i < roots.size(); ++i) {
      out.conditions.push_back(bits_of(i).front());
      out.condition = out.circuit.And(out.condition, out.conditions.back());
    }
    return out;
  }

  // How many numbers are tried for a solution of `component`: one for each
  // value, each of which may be fixed inside the one before, and some more
  // where a first one does not do.
  static auto TriesFor(const Component& component) -> std::size_t {
    return std::min(
        kMostSearched + component.leaves.size(), std::size_t{kDeepest});
  }

  // Whether the values of `component` that relations say differ can each be a
  // number of its own, asked of groups of them all of which differ. False shows
  // that it has no solution, which trying numbers finds only once every way to
  // place the values has failed.
  auto HasNumbersApart(const Component& component) -> bool {
    const std::size_t count = component.leaves.size();
    if (std::ranges::none_of(component.domains, [&](const ValueSet& domain) {
          return domain.CountUpTo(count) < count;
        })) {
      return true;
    }
    const DifferingValues differing = DifferingValuesOf(facts_, component);
    return std::ranges::all_of(
        differing.sets, [&](const std::vector<std::size_t>& set) {
          std::vector<ValueSet> domains;
          for (const std::size_t place : set) {
            domains.push_back(component.domains[place]);
          }
          spent_ += set.size();
          return CanAllDiffer(domains);
        });
  }

  // Whether `component` has a solution, whose numbers are then added to
  // `found`; none where more than `tries` numbers would have to be tried. Its
  // relations each read a value left open.
  auto SearchPart(
      const Component& component, std::size_t& tries, NumbersFound& found)
      -> std::optional<bool> {
    if (!component.relations.empty()) {
      return Search(component, tries, found);
    }
    for (std::size_t i = 0; i < component.leaves.size(); ++i) {
      found.Fix(component.leaves[i], component.domains[i].Least());
    }
    return true;
  }

  // The same of one that has relations, found by fixing one value after
  // another.
  auto Search(
      const Component& component, std::size_t& tries, NumbersFound& found)
      -> std::optional<bool> {
    if (!HasNumbersApart(component)) {
      return false;
    }
    const auto fewest = std::ranges::min_element(
        component.domains, {},
        [&](const ValueSet& domain) { return domain.CountUpTo(tries); });
    const std::uint64_t count = fewest->CountUpTo(tries);
    const auto place =
        static_cast<std::size_t>(fewest - component.domains.begin());
    for (std::uint64_t at = 0; at < count; ++at) {
      if (tries == 0) {
        return std::nullopt;
      }
      --tries;
      const NumbersFound::Mark before = found.Now();
      const std::optional<bool> holds = SearchWith(
          component, place, ValueSet::Of(fewest->At(at)), tries, found);
      if (!holds.has_value() || *holds) {
        return holds;
      }
      found.BackTo(before);
    }
    return false;
  }

  // The same of `component` where the value at `place` is one of `numbers`,
  // which are some of what it may be.
  auto SearchWith(
      Component component, std::size_t place, ValueSet numbers,
      std::size_t& tries, NumbersFound& found) -> std::optional<bool> {
    component.domains[place] = std::move(numbers);
    std::vector<bool> changed(component.leaves.size(), false);
    changed[place] = true;
    return SearchChanged(
        std::move(component), std::move(changed), tries, found);
  }

  // The same of `component`, whose values at the places `changed` names were
  // just narrowed, or have relations that are new.
  auto SearchChanged(
      Component component, std::vector<bool> changed, std::size_t& tries,
      NumbersFound& found) -> std::optional<bool> {
    if (!Settle(component, std::move(changed), found.TakenOut())) {
      return false;
    }
    for (const Component& part : Split(std::move(component))) {
      const std::optional<bool> holds = SearchPart(part, tries, found);
      if (!holds.has_value() || !*holds) {
        return holds;
      }
    }
    return true;
  }

  // The greatest number the value at `place` takes in a solution of
  // `component`, which has one; none where more numbers would have to be tried.
  auto SearchLargest(const Component& component, std::size_t place)
      -> std::optional<std::uint64_t> {
    const ValueSet& domain = component.domains[place];
    // Whether it is the number `at` places after the least, or a greater one.
    const auto reaches = [&](std::uint64_t at) {
      std::size_t tries = kMostSearched;
      NumbersFound found;
      return SearchWith(
          component, place,
          domain &
              ValueSet::Of({.low = domain.At(at), .high = domain.Greatest()}),
          tries, found);
    };
    constexpr std::uint64_t kMostPlaces = std::uint64_t{1} << 63U;
    const std::uint64_t count = domain.CountUpTo(kMostPlaces);
    if (count > kMostPlaces) {
      return std::nullopt;
    }
    // One place it reaches, and the first known to be past all it does. The
    // greatest number often is reached, so that is asked about first.
    std::uint64_t reached = 0;
    std::uint64_t beyond = count;
    for (std::uint64_t at = count - 1; beyond - reached > 1;
         at = reached + ((beyond - reached) / 2)) {
      const std::optional<bool> found = reaches(at);
      if (!found.has_value()) {
        return std::nullopt;
      }
      (*found ? reached : beyond) = at;
    }
    return domain.At(reached);
  }

  auto CanHold(const Component& component) -> bool {
    std::size_t tries = kMostSearched;
    NumbersFound found;
    if (const std::optional<bool> holds = Search(component, tries, found)) {
      return *holds;
    }
    const BitsOfComponent bits = BitsOfValues(component);
    ConstraintSat sat(bits.circuit, *work_);
    for (const CircuitLiteral condition : bits.conditions) {
      sat.Require(condition);
    }
    return sat.Satisfiable({});
  }

  auto DiagramOf(const Component& component, std::size_t nodes)
      -> std::optional<DrawableComponent> {
    const std::size_t before = Spent();
    BitsOfComponent bits = BitsOfValues(component);
    std::optional<ConstraintSampler> sampler;
    if (bits.circuit.NodeCount() <= nodes * kGatesToANode) {
      sampler = ConstraintSampler::OfOneDiagram(
          bits.circuit, bits.condition, bits.inputs, nodes, *work_);
    }
    if (!sampler.has_value()) {
      spent_in_vain_ += Spent() - before;
      return std::nullopt;
    }
    return Drawn(*std::move(sampler), std::move(bits.asked));
  }

  static auto Drawn(ConstraintSampler sampler, std::vector<LeafOfBits> leaves)
      -> DrawableComponent {
    std::optional<Natural> count = sampler.Count();
    return {
        .count = std::move(count),
        .numbers = {},
        .sorts = {},
        .drawn_by = DrawnBits{
            .sampler = std::move(sampler), .leaves = std::move(leaves)}};
  }

  // Of some draws checked, how many were kept, what they took, and how many
  // broke each relation.
  struct ChecksMade {
    std::size_t made = 0;
    std::size_t kept = 0;
    std::size_t spent = 0;
    std::vector<std::size_t> broke;
  };

  // `component` drawn where only some of its relations hold and checked against
  // the others; none where too few are kept for what `budget` allows, or where
  // the one `following` it is worth trying first.
  // Which relations are counted is found by drawing: starting from those that
  // cannot be checked on a draw, the ones that draws break most often are added
  // while what they make together is still cheap to count, those of one kind at
  // a time. Which kind draws do not tell, where they break several each time:
  // it is the one that leaves the least work to draw.
  //
  // The draws made to find these often keep none where one in a hundred is, so
  // more are made of the relations settled on before they are given up.
  auto DrawnAndChecked(
      const Component& component, const BitsOfComponent& bits,
      const QuestionBudget& budget,
      const std::optional<QuestionBudget>& following)
      -> std::optional<DrawablePart> {
    // Enough draws to tell which relations are broken most, and the fewest that
    // still tell where each costs much.
    constexpr std::size_t kMostDraws = 256;
    constexpr std::size_t kFewestDraws = 16;
    // Draws kept once in so many need no further relation counted.
    constexpr std::size_t kDrawsToOneKept = 4;
    const std::size_t first = components_.size();
    const std::size_t to_cover = budget.work / kShareToCover;
    const std::size_t to_do_better =
        std::min(to_cover, budget_.work / kShareToDoBetter);
    std::vector<bool> counted;
    for (const TermId relation : component.relations) {
      counted.push_back(!std::ranges::all_of(
          facts_.ShapeOf(relation).leaves,
          [&](LeafId leaf) { return IsAsked(leaf); }));
    }
    CheckedDraws draws = ChecksOf(bits, counted);
    if (to_cover / draws.CostOfADraw() < kFewestDraws) {
      return std::nullopt;
    }
    const std::size_t most_draws = std::clamp(
        budget.work / kShareToTry / draws.CostOfADraw(), kFewestDraws,
        kMostDraws);
    const std::size_t enough_kept =
        (most_draws + kDrawsToOneKept - 1) / kDrawsToOneKept;
    std::vector<bool> refused(counted.size(), false);
    // Values drawn by what sums of them may be tell apart solutions that differ
    // only in a value not asked for, so that is for a component all of whose
    // values are.
    std::optional<CountedDraws> by_sums;
    ChecksMade checks_by_sums;
    if (!std::ranges::contains(counted, true)) {
      const SumsAndDistances sums(terms_, facts_, component);
      by_sums = SlacksOf(component, sums, bits, budget.nodes);
      if (by_sums.has_value()) {
        checks_by_sums = MakeChecks(by_sums->draws, enough_kept, most_draws);
      }
      if (checks_by_sums.kept < enough_kept) {
        auto weighed = WeighedOf(component, sums, bits, budget.nodes);
        if (weighed.has_value() &&
            (!by_sums.has_value() ||
             WorkOfAll(*weighed) < WorkOfAll(*by_sums))) {
          by_sums = std::move(weighed);
          checks_by_sums = MakeChecks(by_sums->draws, enough_kept, most_draws);
        }
      }
      if (checks_by_sums.kept >= enough_kept) {
        return AnswerBy(std::move(by_sums->draws), first);
      }
    }
    const std::size_t begun = SpentOfTheCall();
    std::optional<CountedProduct> covering =
        CountSome(component, counted, budget.nodes);
    if (!covering.has_value()) {
      return std::nullopt;
    }
    const auto forget_sums = [&] {
      by_sums.reset();
      checks_by_sums = {};
    };
    // What finding which relations to count may take, `at_most` or less where
    // draws are kept as `checks` shows, counting no more being the other way.
    const auto worth_taking = [](const ChecksMade& checks,
                                 std::size_t at_most) {
      return checks.kept == 0
                 ? at_most
                 : std::min(
                       at_most, checks.spent * kSolutionsToCome / checks.kept);
    };
    std::array<RelationsOfAKind, 3> kinds = KindsOf(component);
    ChecksMade checks;
    while (true) {
      if (covering->count.IsZero()) {
        return Unsolvable();
      }
      draws.covering = std::move(covering->product);
      if (by_sums.has_value() &&
          WorkOfAll(*by_sums) >=
              WorkOfAll(draws.covering, covering->count, draws.CostOfADraw())) {
        forget_sums();
      }
      checks = {};
      // Which relations draws break is of use only where more can be counted.
      if (SpentOfTheCall() >= begun + to_cover) {
        break;
      }
      checks = MakeChecks(draws, enough_kept, most_draws);
      if (checks.kept >= enough_kept) {
        return AnswerBy(std::move(draws), first);
      }
      // Too little is left to count any more with, and a larger budget follows.
      if (following.has_value() && checks.spent >= to_cover / 2) {
        if (by_sums.has_value()) {
          break;
        }
        return std::nullopt;
      }
      const auto count_more = [&](std::size_t at_most) {
        const std::size_t until =
            begun + std::min(
                        worth_taking(checks, at_most),
                        worth_taking(checks_by_sums, at_most));
        std::optional<CountedSome> least;
        for (RelationsOfAKind& kind : kinds) {
          auto some = CountMoreOf(
              component, kind, checks, counted, draws.CostOfADraw(),
              budget.nodes, until, refused);
          if (some.has_value() &&
              (!least.has_value() || some->work < least->work)) {
            least = std::move(some);
          }
        }
        return least;
      };
      std::optional<CountedSome> least =
          count_more(by_sums.has_value() ? to_do_better : to_cover);
      // Whether sums answer is asked only once something hangs on it.
      if (!least.has_value() && by_sums.has_value() &&
          to_do_better < to_cover &&
          !AreKeptOftenEnough(
              by_sums->draws, checks_by_sums, most_draws, bits.inputs.size(),
              budget)) {
        forget_sums();
        least = count_more(to_cover);
      }
      if (!least.has_value()) {
        break;
      }
      counted = std::move(least->which);
      covering = std::move(least->solutions);
    }
    if (by_sums.has_value()) {
      draws = std::move(by_sums->draws);
      checks = std::move(checks_by_sums);
    }
    if (!AreKeptOftenEnough(
            draws, checks, most_draws, bits.inputs.size(), budget)) {
      return std::nullopt;
    }
    // Sums counted more finely may keep more, which is worth the budget that
    // follows where the solutions to come take more than all of it.
    if (by_sums.has_value() && by_sums->gains_by_more_nodes &&
        following.has_value() &&
        checks.spent * kSolutionsToCome > following->work * checks.kept) {
      return std::nullopt;
    }
    return AnswerBy(std::move(draws), first);
  }

  // Whether `draws`, of `bit_count` bits each, are kept often enough to answer
  // with, adding to the `checks` made of them, which are first made up to
  // `most_draws`.
  auto AreKeptOftenEnough(
      const CheckedDraws& draws, ChecksMade& checks, std::size_t most_draws,
      std::size_t bit_count, const QuestionBudget& budget) -> bool {
    // What finding a draw that is kept may always take for each bit it gives.
    constexpr std::size_t kVisitsToABit = 32;
    const std::size_t to_find_one =
        std::max(budget.nodes, bit_count * kVisitsToABit);
    // How many draws kept tell what finding one takes. A single one is often
    // luck, which is taken only where no larger budget follows, or where it
    // took so small a share of what it may that luck is no likelier than with
    // more of them.
    const std::size_t enough = budget.nodes < budget_.nodes ? 4 : 1;
    constexpr std::size_t kShareThatTells = 4;
    const auto is_told = [&] {
      return checks.kept >= enough ||
             (checks.kept != 0 &&
              checks.spent * kShareThatTells <= to_find_one * checks.kept);
    };
    DrawRng rng{RandomSeed{2}};
    while (!is_told() && checks.made < most_draws) {
      CheckOne(draws, rng, checks);
    }
    const std::size_t before = SpentOfTheCall();
    while (!is_told()) {
      // The next to be kept may take twice the average, since one in three
      // takes more than the average itself.
      if (SpentOfTheCall() - before >= to_find_one * (checks.kept + 2)) {
        return false;
      }
      CheckOne(draws, rng, checks);
    }
    return true;
  }

  // Makes draws and checks each, until `enough` are kept, `most` are made, or a
  // few show that not half of `enough` would be by then.
  auto MakeChecks(
      const CheckedDraws& draws, std::size_t enough, std::size_t most)
      -> ChecksMade {
    constexpr std::size_t kFew = 64;
    ChecksMade checks;
    DrawRng rng{RandomSeed{1}};
    while (checks.kept < enough && checks.made < most &&
           (checks.made != kFew || checks.kept * most * 2 >= kFew * enough)) {
      CheckOne(draws, rng, checks);
    }
    return checks;
  }
  void CheckOne(const CheckedDraws& draws, DrawRng& rng, ChecksMade& checks) {
    const std::size_t before = work_->Spent();
    SolutionDraw draw(components_, rng, *work_, draws.values.size());
    const std::optional<DrawChecked> checked = draw.DrawOnce(draws);
    if (!checked.has_value()) {
      FailSolutionLost();
    }
    checks.broke.resize(
        std::max(checks.broke.size(), checked->holds.size()), 0);
    for (std::size_t i = 0; i < checked->holds.size(); ++i) {
      checks.broke[i] += checked->holds[i] ? 0 : 1;
    }
    ++checks.made;
    checks.kept += checked->is_kept ? 1 : 0;
    checks.spent += work_->Spent() - before;
  }

  // The part `draws` answer, what was counted from `first` on to find them
  // being let go of where they do not use it.
  auto AnswerBy(CheckedDraws draws, std::size_t first) -> DrawablePart {
    ForgetUnused(draws.covering, first);
    return {
        .node = Add(
            {.count = std::nullopt,
             .numbers = {},
             .sorts = {},
             .drawn_by = std::move(draws)}),
        .named = std::nullopt};
  }

  // The relations of the component `bits` are of, to be checked on draws of its
  // values, but for those that are `counted`.
  static auto ChecksOf(
      const BitsOfComponent& bits, const std::vector<bool>& counted)
      -> CheckedDraws {
    std::vector<CheckedDraws::ValueRead> values;
    auto next = bits.inputs.begin();
    for (const LeafOfBits& of : bits.asked) {
      const auto end = next + static_cast<std::ptrdiff_t>(of.bits.chosen);
      values.push_back({.leaf = of.leaf, .inputs = {next, end}});
      next = end;
    }
    CircuitBits relations;
    relations.reserve(counted.size());
    for (std::size_t i = 0; i < counted.size(); ++i) {
      relations.push_back(counted[i] ? kTrueLiteral : bits.conditions[i]);
    }
    return {
        .covering = {},
        .values = std::move(values),
        .input_count = bits.circuit.InputCount(),
        .relations = CircuitFunction(bits.circuit, relations)};
  }

  // The solutions of `component` where only the relations `which` names must
  // hold; none, leaving nothing behind, where counting them costs more than
  // `nodes` allows.
  auto CountSome(
      const Component& component, const std::vector<bool>& which,
      std::size_t nodes) -> std::optional<CountedProduct> {
    BeginWithin(nodes);
    Component some{
        .leaves = component.leaves,
        .domains = component.domains,
        .relations = {}};
    for (std::size_t i = 0; i < which.size(); ++i) {
      if (which[i]) {
        some.relations.push_back(component.relations[i]);
      }
    }
    const std::size_t first = components_.size();
    auto counted = CountParts(std::move(some), Progress{}, CountedProduct{});
    if (!counted.has_value()) {
      Forget(first);
    }
    return counted;
  }

  // What draws of some solutions take: how many of the solutions there are, and
  // the draws themselves.
  struct CountedDraws {
    Natural count;
    CheckedDraws draws;
    // Whether a larger budget may leave more of the draws kept.
    bool gains_by_more_nodes = false;
  };
  // The values of `component`, all of which are asked for, drawn by slacks;
  // none where they are not tied so or counting them costs more than `nodes`
  // allows. `sums` are of the component.
  auto SlacksOf(
      const Component& component, const SumsAndDistances& sums,
      const BitsOfComponent& bits, std::size_t nodes)
      -> std::optional<CountedDraws> {
    BeginWithin(nodes);
    CountingBudget budget = LeftToCount();
    const std::size_t to_read = budget.read;
    auto values = ValuesBySlacks::Of(component, sums, budget);
    spent_ += (to_read - budget.read) / kWordsReadToAVisit;
    if (!values.has_value()) {
      return std::nullopt;
    }
    CountedDraws out{
        .count = values->Count(),
        .draws = ChecksOf(bits, values->RelationsThatHold()),
        .gains_by_more_nodes = !values->IsSumExact()};
    out.draws.covering = *std::move(values);
    return out;
  }

  // The same drawn by the weights of its sums, whole or, where one value of few
  // numbers ties several others, with each number of that.
  auto WeighedOf(
      const Component& component, const SumsAndDistances& sums,
      const BitsOfComponent& bits, std::size_t nodes)
      -> std::optional<CountedDraws> {
    if (sums.Sums().empty()) {
      return std::nullopt;
    }
    BeginWithin(nodes);
    CountingBudget budget = LeftToCount();
    const std::size_t to_read = budget.read;
    const std::array whole{
        WeighedTotals::Case{.fixed = {}, .component = component}};
    auto values = WeighedTotals::Of(terms_, facts_, whole, budget);
    std::vector<bool> holding;
    if (values.has_value()) {
      holding = values->RelationsThatHold().front();
    } else if (const auto place = SharedValueOf(component, sums)) {
      if (const auto cases = CasesOf(component, *place)) {
        values = WeighedTotals::Of(terms_, facts_, *cases, budget);
      }
      // What is left of a relation beside a number is not told apart from what
      // is left of the others, so all of them are checked unless all hold.
      holding.assign(
          component.relations.size(),
          values.has_value() &&
              std::ranges::none_of(
                  values->RelationsThatHold(), [](const auto& of_case) {
                    return std::ranges::contains(of_case, false);
                  }));
    }
    spent_ += (to_read - budget.read) / kWordsReadToAVisit;
    if (!values.has_value()) {
      return std::nullopt;
    }
    CountedDraws out{
        .count = values->Count(),
        .draws = ChecksOf(bits, holding),
        .gains_by_more_nodes = !values->IsAsFineAsCanBe()};
    out.draws.covering = *std::move(values);
    return out;
  }

  // The place of the value of few numbers that the most relations of
  // `component` read and that no sum adds; none where there is none.
  auto SharedValueOf(const Component& component, const SumsAndDistances& sums)
      -> std::optional<std::size_t> {
    constexpr std::uint64_t kFewNumbers = 16;
    std::vector<std::size_t> readers(component.leaves.size(), 0);
    for (const TermId relation : component.relations) {
      for (const LeafId leaf : facts_.ShapeOf(relation).leaves) {
        ++readers[component.PlaceOf(leaf)];
      }
    }
    std::optional<std::size_t> most;
    for (std::size_t i = 0; i < readers.size(); ++i) {
      const bool is_added = std::ranges::any_of(
          sums.Sums(),
          [&](const auto& sum) { return sum.coefficients[i] != 0; });
      if (!is_added && readers[i] > 1 &&
          component.domains[i].Count() <= Natural{kFewNumbers} &&
          (!most.has_value() || readers[i] > readers[*most])) {
        most = i;
      }
    }
    return most;
  }

  // What is left of `component` for each number of the value at `place`; none
  // where a value left is told by another.
  auto CasesOf(const Component& component, std::size_t place)
      -> std::optional<std::vector<WeighedTotals::Case>> {
    std::vector<WeighedTotals::Case> cases;
    for (const ValueRange& range : component.domains[place].Ranges()) {
      for (std::uint64_t number = range.low;; ++number) {
        spent_ += 1 + (SizeOf(component) / kCopiesToAVisit);
        WeighedTotals::Case of{.fixed = {}, .component = component};
        of.component.domains[place] = ValueSet::Of(number);
        std::vector<bool> changed(component.leaves.size(), false);
        changed[place] = true;
        ProductOfParts beside;
        if (Settle(of.component, std::move(changed), beside)) {
          if (!beside.told.empty()) {
            return std::nullopt;
          }
          of.fixed = std::move(beside.fixed);
          cases.push_back(std::move(of));
        }
        if (number == range.high) {
          break;
        }
      }
    }
    return cases;
  }

  // The work of drawing as many solutions of `of` as there are.
  auto WorkOfAll(const CountedDraws& of) -> Natural {
    return WorkOfAll(of.draws.covering, of.count, of.draws.CostOfADraw());
  }

  // The work of drawing `count` solutions of `covering`, each draw checked at
  // `cost_of_a_check`, as far as one draw tells. However a component is drawn,
  // as many of what is drawn are kept as it has solutions, so of two ways the
  // one of less work finds one sooner.
  auto WorkOfAll(
      const Covering& covering, const Natural& count,
      std::size_t cost_of_a_check) -> Natural {
    if (count.IsZero()) {
      return count;
    }
    const std::size_t before = SpentOfTheCall();
    DrawRng rng{RandomSeed{1}};
    SolutionDraw draw(components_, rng, *work_, 0);
    if (!draw.DrawOnce(covering).has_value()) {
      FailSolutionLost();
    }
    return count * Natural{SpentOfTheCall() - before + cost_of_a_check};
  }

  // The places of a component's relations of one kind, and how many of them may
  // be tried at once beside what is counted: as many as were not too many the
  // last time, since the more is counted the fewer more can be.
  struct RelationsOfAKind {
    std::vector<std::size_t> places;
    std::size_t most_at_once;
  };
  // The relations of `component` by kind: that values differ, what else ties
  // two values, and what ties more. Those of one kind are cheap to count
  // together where several kinds may not be.
  auto KindsOf(const Component& component) -> std::array<RelationsOfAKind, 3> {
    const DifferingValues differing_values =
        DifferingValuesOf(facts_, component);
    const std::size_t all = component.relations.size();
    std::vector<std::size_t> differing;
    std::vector<std::size_t> of_two;
    std::vector<std::size_t> of_more;
    for (std::size_t i = 0; i < all; ++i) {
      if (differing_values.only_differ[i]) {
        differing.push_back(i);
      } else if (facts_.ShapeOf(component.relations[i]).leaves.size() <= 2) {
        of_two.push_back(i);
      } else {
        of_more.push_back(i);
      }
    }
    return {
        {{.places = std::move(differing), .most_at_once = all},
         {.places = std::move(of_two), .most_at_once = all},
         {.places = std::move(of_more), .most_at_once = all}}};
  }

  // The relations `which` names, their solutions, and the work of drawing as
  // many as those are.
  struct CountedSome {
    std::vector<bool> which;
    CountedProduct solutions;
    Natural work;
  };
  auto CountAndWeigh(
      const Component& component, std::vector<bool> which, std::size_t nodes,
      std::size_t cost_of_a_check) -> std::optional<CountedSome> {
    auto solutions = CountSome(component, which, nodes);
    if (!solutions.has_value()) {
      return std::nullopt;
    }
    Natural work =
        WorkOfAll(solutions->product, solutions->count, cost_of_a_check);
    return CountedSome{
        .which = std::move(which),
        .solutions = *std::move(solutions),
        .work = std::move(work)};
  }

  // Counts, beside the relations `counted` names, those of `kind` that `checks`
  // show broken most, or as many of them as `nodes` allows; none where it
  // allows not one or the call has spent `until`. One that cannot be counted
  // even alone is `refused` from then on.
  auto CountMoreOf(
      const Component& component, RelationsOfAKind& kind,
      const ChecksMade& checks, const std::vector<bool>& counted,
      std::size_t cost_of_a_check, std::size_t nodes, std::size_t until,
      std::vector<bool>& refused) -> std::optional<CountedSome> {
    while (SpentOfTheCall() < until) {
      std::vector<std::size_t> next =
          MostBroken(checks, kind.places, counted, refused);
      if (next.empty()) {
        return std::nullopt;
      }
      next.resize(std::min(next.size(), kind.most_at_once));
      std::vector<bool> more = counted;
      for (const std::size_t i : next) {
        more[i] = true;
      }
      auto least = CountAndWeigh(component, more, nodes, cost_of_a_check);
      if (!least.has_value()) {
        if (next.size() == 1) {
          refused[next.front()] = true;
        } else {
          kind.most_at_once = next.size() / 2;
        }
        continue;
      }
      // Of relations every draw breaks, draws do not tell which to count.
      if (next.size() == 1 && checks.broke[next.front()] == checks.made) {
        for (const std::size_t i :
             MostBroken(checks, kind.places, more, refused)) {
          if (checks.broke[i] < checks.made || SpentOfTheCall() >= until) {
            break;
          }
          std::vector<bool> instead = counted;
          instead[i] = true;
          auto other = CountAndWeigh(
              component, std::move(instead), nodes, cost_of_a_check);
          if (other.has_value() && other->work < least->work) {
            least = std::move(other);
          }
        }
      }
      return least;
    }
    return std::nullopt;
  }

  // The relations of `kind` neither counted nor refused that draws broke at
  // least half as often as any other of them, the one broken most often first.
  static auto MostBroken(
      const ChecksMade& checks, std::span<const std::size_t> kind,
      const std::vector<bool>& counted, const std::vector<bool>& refused)
      -> std::vector<std::size_t> {
    std::vector<std::size_t> most;
    for (const std::size_t i : kind) {
      if (!counted[i] && !refused[i] && checks.broke[i] != 0) {
        most.push_back(i);
      }
    }
    const auto times = [&](std::size_t i) { return checks.broke[i]; };
    std::ranges::stable_sort(most, std::greater{}, times);
    const std::size_t worst = most.empty() ? 0 : times(most.front());
    std::erase_if(most, [&](std::size_t i) { return times(i) * 2 < worst; });
    return most;
  }

  // A component no values make every relation of hold.
  auto Unsolvable() -> DrawablePart {
    return {
        .node = Add(
            {.count = Natural{},
             .numbers = {},
             .sorts = {},
             .drawn_by = NothingDrawn{}}),
        .named = std::nullopt};
  }

  // The component `bits` are of drawn over them; none where no draw is seen to
  // be kept.
  auto DrawnOverBits(const BitsOfComponent& bits)
      -> std::optional<DrawablePart> {
    // Taking them apart reads them more than once before a draw is tried.
    if (bits.circuit.CostOfMaking() > budget_.work / kShareToState) {
      return std::nullopt;
    }
    auto sampler = ConstraintSampler::Of(
        bits.circuit, bits.condition, bits.inputs, budget_, *work_);
    if (!sampler.has_value()) {
      return std::nullopt;
    }
    return DrawablePart{
        .node = Add(Drawn(*std::move(sampler), bits.asked)),
        .named = std::nullopt};
  }

  // `component` drawn by steps from a solution found at random. Each step draws
  // as many of its values as it can afford to count.
  auto Walked(const Component& component, BitsOfComponent bits)
      -> DrawablePart {
    std::vector<TermId> roots;
    std::vector<std::size_t> asked;
    for (std::size_t i = 0; i < component.leaves.size(); ++i) {
      roots.push_back(terms_.TermOf(component.leaves[i]));
      if (IsAsked(component.leaves[i])) {
        asked.push_back(i);
      }
    }
    roots.insert(
        roots.end(), component.relations.begin(), component.relations.end());
    BlockedWalk walk{
        .text = terms_.Numbered(roots),
        .domains = component.domains,
        .asked = std::move(asked),
        .circuit = std::move(bits.circuit),
        .condition = bits.condition,
        .inputs = std::move(bits.inputs),
        .leaves = std::move(bits.asked),
        .nodes_of_a_step = budget_.work / kWorkToANodeOfAStep};
    SpendDone();
    if (!PlanSteps(walk, budget_.work / kShareToADraw, *work_)) {
      return Unsolvable();
    }
    return {
        .node = Add(
            {.count = std::nullopt,
             .numbers = {},
             .sorts = {},
             .drawn_by = std::move(walk)}),
        .named = std::nullopt};
  }

  // The numbers the value at `place` is fixed to in turn, with how many each
  // stands for; none where there are more than `most`.
  static auto BranchesOf(
      const Component& component, std::size_t place, const ComponentKey& key,
      std::uint64_t most) -> std::optional<std::vector<Branch>> {
    std::vector<Branch> out;
    const ValueSet& domain = component.domains[place];
    const auto add = [&](NumbersOfABranch numbers, Natural times) {
      out.push_back(
          {.numbers = numbers,
           .times = std::move(times),
           .up_to = Natural{},
           .rest = {}});
    };
    const std::optional<Sort>& sort = key.sort_of[place];
    if (!sort.has_value()) {
      if (domain.CountUpTo(most) > most) {
        return std::nullopt;
      }
      for (const ValueRange& range : domain.Ranges()) {
        for (std::uint64_t number = range.low;; ++number) {
          add(OneNumber{number}, Natural{1});
          if (number == range.high) {
            break;
          }
        }
      }
      return out;
    }
    for (const LikeRuns& runs : key.runs) {
      for (std::size_t offset = 0; offset < runs.length; ++offset) {
        const auto& [of_sort, number] = key.numbers.named[runs.first + offset];
        if (of_sort == *sort && domain.Contains(number)) {
          add(NumberOfLikeRuns{.runs = runs, .offset = offset},
              Natural{runs.count});
        }
      }
    }
    for (std::size_t at = 0; at < key.numbers.alike.size(); ++at) {
      const auto& [of_sort, numbers] = key.numbers.alike[at];
      if (of_sort == *sort && domain.Contains(numbers.Least())) {
        add(NumberOfAlike{at}, numbers.Count());
      }
    }
    return out.size() > most ? std::nullopt : std::optional(std::move(out));
  }

  // The first number `numbers` stands for.
  static auto FirstOf(
      const NumbersOfABranch& numbers, const NumbersInOrder& in_order)
      -> std::uint64_t {
    return std::visit(
        Overloaded{
            [](const OneNumber& one) { return one.number; },
            [&](const NumberOfLikeRuns& like) {
              return in_order.named[like.runs.first + like.offset].number;
            },
            [&](const NumberOfAlike& of) {
              return in_order.alike[of.at].numbers.Least();
            }},
        numbers);
  }

  auto CountByFixing(
      const Component& component, const std::vector<bool>& asked,
      const ComponentKey& key, Progress so_far)
      -> std::optional<DrawableComponent> {
    std::vector<std::size_t> readers(component.leaves.size(), 0);
    for (const TermId relation : component.relations) {
      for (const LeafId leaf : facts_.ShapeOf(relation).leaves) {
        ++readers[component.PlaceOf(leaf)];
      }
    }
    // The value with the fewest branches for each relation it makes simpler.
    std::optional<std::size_t> best;
    std::vector<Branch> branches;
    for (std::size_t place = 0; place < component.leaves.size(); ++place) {
      if (!asked[place]) {
        continue;
      }
      // As many as leave it the better of the two.
      const std::uint64_t most =
          best.has_value() && !branches.empty()
              ? std::min<std::uint64_t>(
                    kMostBranches,
                    ((branches.size() * readers[place]) - 1) / readers[*best])
              : kMostBranches;
      if (auto of = BranchesOf(component, place, key, most)) {
        best = place;
        branches = *std::move(of);
      }
    }
    if (!best.has_value()) {
      return std::nullopt;
    }
    ++so_far.depth;
    Natural count;
    FixedValue fixed{.leaf = component.leaves[*best], .branches = {}};
    for (Branch& branch : branches) {
      Component one = component;
      one.domains[*best] = ValueSet::Of(FirstOf(branch.numbers, key.numbers));
      auto counted = CountFixed(std::move(one), *best, so_far);
      if (!counted.has_value()) {
        return std::nullopt;
      }
      if (counted->count.IsZero()) {
        continue;
      }
      // The value itself is told by which numbers the branch stands for.
      std::erase_if(counted->product.fixed, [&](const auto& drawn) {
        return drawn.first == fixed.leaf;
      });
      count = count + (branch.times * counted->count);
      branch.up_to = count;
      branch.rest = std::move(counted->product);
      fixed.branches.push_back(std::move(branch));
    }
    return DrawableComponent{
        .count = std::move(count),
        .numbers = {},
        .sorts = {},
        .drawn_by = std::move(fixed)};
  }

  ConstraintTerms terms_;
  TermFacts facts_;
  RandomizeWork* work_;
  // What the question plans on.
  QuestionBudget budget_;
  // The values the terms asked for are made of, and by value.
  std::vector<LeafId> asked_leaves_;
  std::vector<bool> is_asked_;
  std::vector<DrawableComponent> components_;
  // The components counted so far, by their keys.
  std::unordered_map<std::vector<std::uint64_t>, NodeIndex, ComponentKeyHash>
      known_;
  // Since the call's work was last spent: how many terms had been visited, and
  // what was done beside those visited since.
  std::size_t visited_before_ = 0;
  std::size_t spent_ = 0;
  // Of the part being counted: the budget it is counted within now; what the
  // call had spent before it; and what diagrams of it that did not fit have
  // cost.
  std::size_t nodes_ = 0;
  std::size_t work_before_ = 0;
  std::size_t spent_in_vain_ = 0;
};

auto FirstSolution(const BlockedWalk& walk, DrawRng& rng, RandomizeWork& work)
    -> std::optional<DrawnNumbers> {
  ConstraintSat sat(walk.circuit, work);
  sat.Require(walk.condition);
  const std::optional<std::vector<bool>> bits =
      std::move(sat).AnswerAtRandom(walk.inputs, rng);
  if (!bits.has_value()) {
    return std::nullopt;
  }
  return NumbersOf(walk.leaves, *bits);
}

// Draws a block of `numbers`, picked at random, again beside the others; false
// where counting what they may be together costs too much.
auto TakeStep(
    const BlockedWalk& walk, DrawnNumbers& numbers, DrawRng& rng,
    RandomizeWork& work) -> bool {
  std::vector<bool> block(numbers.size(), false);
  // Every block of the size is as likely as any other.
  std::size_t left = walk.block;
  for (std::size_t i = 0; i < numbers.size(); ++i) {
    if (DrawBelow(rng, numbers.size() - i) < left) {
      block[i] = true;
      --left;
    }
  }
  return SolutionCounter(walk.text, work).DrawBlock(walk, block, numbers, rng);
}

auto SolutionAfterSteps(
    const BlockedWalk& walk, DrawRng& rng, RandomizeWork& work)
    -> std::optional<DrawnNumbers> {
  std::optional<DrawnNumbers> numbers = FirstSolution(walk, rng, work);
  if (numbers.has_value()) {
    for (std::size_t step = 0; step < walk.steps; ++step) {
      // One that costs too much leaves the solution as it is.
      std::ignore = TakeStep(walk, *numbers, rng, work);
    }
  }
  return numbers;
}

auto PlanSteps(
    BlockedWalk& walk, std::size_t work_of_a_draw, RandomizeWork& work)
    -> bool {
  // How many steps of a size are tried before it is taken.
  constexpr std::size_t kStepsTried = 4;
  // How often a draw picks each value, where it can afford to.
  constexpr std::size_t kTimesPicked = 16;
  DrawRng rng{RandomSeed{1}};
  std::optional<DrawnNumbers> numbers = FirstSolution(walk, rng, work);
  if (!numbers.has_value()) {
    return false;
  }
  const std::size_t values = numbers->size();
  const auto affords = [&] {
    for (std::size_t i = 0; i < kStepsTried; ++i) {
      if (!TakeStep(walk, *numbers, rng, work)) {
        return false;
      }
    }
    return true;
  };
  for (walk.block = values; walk.block != 0;) {
    walk.block = std::max<std::size_t>(walk.block * 3 / 4, 1);
    const std::size_t before = work.Spent();
    if (affords() || walk.block == 1) {
      const std::size_t cost = 1 + ((work.Spent() - before) / kStepsTried);
      walk.steps =
          std::min(kTimesPicked * values / walk.block, work_of_a_draw / cost);
      break;
    }
  }
  return true;
}

}  // namespace

auto ConditionedTerms::Hash::operator()(const ConditionedTerms& stated) const
    -> std::size_t {
  std::size_t seed = NumberedTerms::Hash{}(stated.text);
  base::HashCombine(seed, stated.conditions);
  return seed;
}

struct CountedSolutions::Counted {
  CountedProblem whole;
};

CountedSolutions::CountedSolutions(
    const ConditionedTerms& stated, const QuestionBudget& budget,
    const PartAnswers& parts, RandomizeWork& work)
    : counted_(
          std::make_unique<const Counted>(Counted{
              .whole = SolutionCounter(stated.text, work)
                           .Solutions(
                               stated.text.roots, stated.conditions, budget,
                               &parts)})) {
}

CountedSolutions::CountedSolutions(
    const ConditionedTerms& stated, const QuestionBudget& budget,
    RandomizeWork& work)
    : counted_(
          std::make_unique<const Counted>(Counted{
              .whole = SolutionCounter(stated.text, work)
                           .Solutions(
                               stated.text.roots, stated.conditions, budget,
                               nullptr)})) {
}

CountedSolutions::CountedSolutions(CountedSolutions&&) noexcept = default;
auto CountedSolutions::operator=(CountedSolutions&&) noexcept
    -> CountedSolutions& = default;
CountedSolutions::~CountedSolutions() = default;

auto CountWithinBudget(
    const ConditionedTerms& stated, const QuestionBudget& budget,
    RandomizeWork& work) -> std::optional<Natural> {
  SolutionCounter counter(stated.text, work);
  auto found = counter.Count(stated.text.roots, stated.conditions, budget);
  counter.SpendDone();
  return found;
}

auto LargestBySearch(const ConditionedTerms& stated, RandomizeWork& work)
    -> std::optional<LargestNumbers> {
  SolutionCounter counter(stated.text, work);
  auto found = counter.Largest(stated.text.roots, stated.conditions);
  counter.SpendDone();
  return found;
}

struct SearchedConditions::Held {
  SolutionCounter counter;
  StatedTogether stated;
  // What the last question found of the one it asked about, which taking that
  // one begins from.
  struct Asked {
    std::size_t place;
    JoinedParts joined;
  };
  std::optional<Asked> last;

  Held(const ConditionedTerms& of, RandomizeWork& work)
      : counter(of.text, work),
        stated(counter.Together(of.text.roots, of.conditions)) {
    counter.SpendDone();
  }
  Held(const Held& other, RandomizeWork& work)
      : counter(other.counter, work), stated(other.stated) {
    counter.SpendDone();
  }

  void Ask(std::size_t place) {
    last = Asked{
        .place = place,
        .joined = counter.Joined(
            stated.held, std::span(stated.asked).subspan(place, 1))};
    counter.SpendDone();
  }
};

SearchedConditions::SearchedConditions(
    const ConditionedTerms& stated, RandomizeWork& work)
    : held_(std::make_unique<Held>(stated, work)) {
}
SearchedConditions::SearchedConditions(
    const SearchedConditions& other, RandomizeWork& work)
    : held_(std::make_unique<Held>(*other.held_, work)) {
}
SearchedConditions::SearchedConditions(SearchedConditions&&) noexcept = default;
auto SearchedConditions::operator=(SearchedConditions&&) noexcept
    -> SearchedConditions& = default;
SearchedConditions::~SearchedConditions() = default;

auto SearchedConditions::Hold() const -> std::optional<bool> {
  return held_->stated.holds;
}

auto SearchedConditions::Satisfiable(std::size_t asked) -> std::optional<bool> {
  held_->Ask(asked);
  return held_->last->joined.holds;
}

void SearchedConditions::Require(std::size_t asked) {
  if (!held_->last.has_value() || held_->last->place != asked) {
    held_->Ask(asked);
  }
  SolutionCounter::Take(held_->stated.held, std::move(held_->last->joined));
  held_->last.reset();
}

auto SearchedConditions::HeldBytes() const -> std::size_t {
  std::size_t bytes = sizeof(Held) + held_->counter.HeldBytes();
  for (const auto& [part, solution] : held_->stated.held.parts) {
    bytes += sizeof(SolvableComponent) +
             (part.leaves.size() *
              (sizeof(LeafId) + sizeof(ValueSet) + sizeof(std::uint64_t))) +
             (part.relations.size() * sizeof(TermId));
    for (const ValueSet& domain : part.domains) {
      bytes += domain.HeldBytes();
    }
  }
  return bytes;
}

namespace {

// The number of each value of a solution of `problem`, by the values; none
// where it has none.
auto DrawnOf(const CountedProblem& problem, DrawRng& rng, RandomizeWork& work)
    -> std::optional<DrawnNumbers> {
  SolutionDraw draw(problem.components, rng, work, problem.asked.size());
  if (!draw.Draw(problem)) {
    return std::nullopt;
  }
  return std::move(draw).InOrder();
}

// Sets `words`, which are zero, to what `term` is where the values are `drawn`.
void ReadTerm(
    const AskedTerm& term, const DrawnNumbers& drawn,
    std::span<std::uint64_t> words) {
  std::uint32_t first = 0;
  for (const AskedPart& part : term.parts) {
    const std::uint64_t number = std::visit(
        Overloaded{
            [](std::uint64_t held) { return held; },
            [&](LeafId leaf) {
              return std::ranges::lower_bound(
                         drawn, leaf, {},
                         &std::pair<LeafId, std::uint64_t>::first)
                  ->second;
            }},
        part.of);
    const std::uint32_t shift = first % kWordBits;
    words[first / kWordBits] |= number << shift;
    // A part is at most a word wide, so one that starts a word ends in it.
    if (shift != 0 && shift + part.width > kWordBits) {
      words[(first / kWordBits) + 1] |= number >> (kWordBits - shift);
    }
    first += part.width;
  }
}

}  // namespace

auto CountedSolutions::Draw(DrawRng& rng, RandomizeWork& work) const
    -> std::optional<std::vector<TermValue>> {
  const std::optional<DrawnNumbers> drawn = DrawnOf(counted_->whole, rng, work);
  if (!drawn.has_value()) {
    return std::nullopt;
  }
  std::vector<TermValue> values;
  values.reserve(counted_->whole.asked.size());
  for (const AskedTerm& term : counted_->whole.asked) {
    ReadTerm(
        term, *drawn,
        values.emplace_back(value::WordCountForBits(term.width), 0));
  }
  return values;
}

auto CountedSolutions::DrawNumbers(
    std::span<const LeafId> named, DrawRng& rng, RandomizeWork& work,
    std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const -> bool {
  const std::optional<DrawnNumbers> own = DrawnOf(counted_->whole, rng, work);
  if (!own.has_value()) {
    return false;
  }
  for (std::size_t i = 0; i < named.size(); ++i) {
    std::uint64_t number = 0;
    ReadTerm(counted_->whole.asked[i], *own, std::span(&number, 1));
    drawn.emplace_back(named[i], number);
  }
  return true;
}

auto CountedSolutions::Empty() const -> bool {
  return !counted_->whole.product.has_value();
}

auto CountedSolutions::Uniform() const -> bool {
  const auto& [asked, product, components, answered] = counted_->whole;
  return !product.has_value() ||
         (std::ranges::all_of(
              product->parts,
              [&](const DrawablePart& part) {
                return components[part.node].Uniform();
              }) &&
          std::ranges::all_of(answered, [](const AnsweredPart& part) {
            return part.solutions->Uniform();
          }));
}

auto CountedSolutions::HeldBytes() const -> std::size_t {
  const auto& [asked, product, components, answered] = counted_->whole;
  std::size_t bytes = sizeof(Counted);
  // Parts that say the same hold one answer.
  std::unordered_set<const CountedSolutions*> met;
  for (const AnsweredPart& part : answered) {
    bytes += sizeof(AnsweredPart) + (part.asked.size() * sizeof(LeafId));
    if (met.insert(part.solutions.get()).second) {
      bytes += part.solutions->HeldBytes();
    }
  }
  for (const AskedTerm& term : asked) {
    bytes += sizeof(AskedTerm) + (term.parts.size() * sizeof(AskedPart));
  }
  if (product.has_value()) {
    bytes += BytesOf(*product);
  }
  for (const DrawableComponent& component : components) {
    bytes += BytesOf(component);
  }
  return bytes;
}

}  // namespace lyra::runtime

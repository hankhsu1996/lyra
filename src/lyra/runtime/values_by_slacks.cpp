#include "lyra/runtime/values_by_slacks.hpp"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <map>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/distinct_values.hpp"
#include "lyra/runtime/equivalence_classes.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/linear_relation.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/sum_by_blocks.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/ways_by_number.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

// The most values, and the most a sum may count one of them, with which no sum
// over values of a word passes what an integer holds.
constexpr std::size_t kMostValues = std::size_t{1} << 12U;
constexpr Integer kMostTimes = Integer{1} << 32U;

// The most that divides what each of the numbers of `ranges` lies past the
// least: zero where that is the only one.
auto StrideOf(std::span<const IntegerRange> ranges) -> Integer {
  Integer stride = 0;
  for (const IntegerRange& range : ranges) {
    if (range.low != range.high) {
      return 1;
    }
    stride = CommonDivisor(stride, range.low - ranges.front().low);
  }
  return stride;
}

}  // namespace

class ValuesBySlacks::Builder {
 public:
  Builder(
      const ConstraintTerms& terms, TermFacts& facts,
      const Component& component, CountingBudget& budget)
      : terms_(&terms),
        component_(&component),
        budget_(&budget),
        differing_(DifferingValuesOf(facts, component)),
        is_signed_(component.leaves.size()),
        sets_of_(component.leaves.size()) {
    for (std::size_t set = 0; set < differing_.sets.size(); ++set) {
      for (const std::size_t place : differing_.sets[set]) {
        sets_of_[place].push_back(set);
      }
    }
    Read(facts);
  }

  auto Build() && -> std::optional<ValuesBySlacks> {
    std::optional<Layout> best;
    for (const Sum& sum : sums_) {
      auto layout = BestLayoutOf(sum);
      if (layout.has_value() &&
          (!best.has_value() || layout->size < best->size)) {
        best = std::move(layout);
      }
    }
    return best.has_value() ? Counted(*std::move(best)) : std::nullopt;
  }

 private:
  // How far one value lies past another.
  struct Tie {
    IntegerRange apart;
    // The relations that say so.
    std::vector<std::size_t> relations;
  };
  struct Sum {
    // The relations that say so.
    std::vector<std::size_t> relations;
    // By the values.
    std::vector<Integer> coefficients;
    std::vector<IntegerRange> sums;
  };
  // A value tied to another, and how far past that it lies.
  struct Neighbour {
    std::size_t place = 0;
    IntegerRange apart;
  };
  // Values as one sum leaves them to be told: what ties each to others, no way
  // around leading back, and from where to where each lies.
  struct Forest {
    std::vector<std::vector<Neighbour>> tied;
    std::vector<IntegerRange> bounds;
    // What divides how far any two numbers of each lie apart.
    std::vector<Integer> strides;
    std::vector<std::vector<std::size_t>> in_turn;
    std::vector<bool> holding;
  };
  struct Step {
    std::size_t place = 0;
    // The step before it that tells it.
    std::optional<std::size_t> from;
    Integer plus = 0;
    // The most its slack may be.
    Integer slack = 0;
  };
  // Values tied together, the first of them told by none, and how far each
  // moves for each number more of a slack.
  struct Tree {
    std::vector<Step> steps;
    Integer stride = 1;
  };
  // How many ways there may be to choose the slacks, about: a part of one, at
  // least a half, times a power of two.
  struct Size {
    int exponent = 1;
    double part = 0.5;

    auto operator<=>(const Size&) const = default;
  };
  struct Layout {
    const Sum* sum = nullptr;
    Forest forest;
    std::vector<Tree> trees;
    Size size;
  };
  // What a slack adds to the sum for each number more, and the value it is of
  // where every slack is zero.
  struct Weighed {
    std::vector<Integer> times;
    std::vector<Integer> at_zero;
  };

  [[nodiscard]] auto Spend(std::size_t words) -> bool {
    if (words > budget_->read) {
      return false;
    }
    budget_->read -= words;
    return true;
  }

  // Takes in the relations that are a distance of two values, or a sum of more.
  void Read(TermFacts& facts) {
    const std::vector<TermId>& relations = component_->relations;
    bool has_sum = false;
    for (std::size_t i = 0; i < relations.size(); ++i) {
      has_sum = has_sum || (!differing_.only_differ[i] &&
                            facts.ShapeOf(relations[i]).leaves.size() > 2);
    }
    if (!has_sum || component_->leaves.size() > kMostValues) {
      return;
    }
    for (std::size_t i = 0; i < relations.size(); ++i) {
      const TermId relation = relations[i];
      if (differing_.only_differ[i]) {
        continue;
      }
      auto linear = LinearRelationOf(*terms_, facts, *component_, relation);
      if (linear.has_value() && ReadsAlike(*linear)) {
        Take(i, *linear);
      }
    }
  }

  // Whether `relation` adds each value as the integer those before it do.
  auto ReadsAlike(const LinearRelation& relation) -> bool {
    const auto reading = [&](const Addend& addend) -> std::optional<bool>& {
      return is_signed_[component_->PlaceOf(addend.leaf)];
    };
    for (const Addend& addend : relation.addends) {
      const auto* added = std::get_if<AsInteger>(&addend.adds);
      if (added == nullptr ||
          reading(addend).value_or(added->is_signed) != added->is_signed) {
        return false;
      }
    }
    for (const Addend& addend : relation.addends) {
      reading(addend) = std::get<AsInteger>(addend.adds).is_signed;
    }
    return true;
  }

  void Take(std::size_t at, const LinearRelation& relation) {
    const auto& [addends, sums] = relation;
    if (addends.size() > 2) {
      std::vector<Integer> coefficients(component_->leaves.size(), 0);
      for (const Addend& addend : addends) {
        if (addend.coefficient > kMostTimes ||
            addend.coefficient < -kMostTimes) {
          return;
        }
        coefficients[component_->PlaceOf(addend.leaf)] = addend.coefficient;
      }
      // One relation may say the least a sum is and another the most.
      const auto same =
          std::ranges::find(sums_, coefficients, &Sum::coefficients);
      if (same != sums_.end()) {
        same->sums = Intersection(same->sums, sums);
        same->relations.push_back(at);
        return;
      }
      sums_.push_back(
          {.relations = {at},
           .coefficients = std::move(coefficients),
           .sums = sums});
      return;
    }
    if (addends.size() != 2 || sums.size() != 1 ||
        addends.front().coefficient != 1 || addends.back().coefficient != -1) {
      return;
    }
    const std::size_t to = component_->PlaceOf(addends.front().leaf);
    const std::size_t from = component_->PlaceOf(addends.back().leaf);
    // What a relation adds goes by the values, so all of one pair say how far
    // the same one lies past the other.
    Tie& tie = ties_
                   .try_emplace(
                       {from, to}, Tie{.apart = sums.front(), .relations = {}})
                   .first->second;
    tie.apart = {
        .low = std::max(tie.apart.low, sums.front().low),
        .high = std::min(tie.apart.high, sums.front().high)};
    tie.relations.push_back(at);
  }

  [[nodiscard]] auto IntegersAt(std::size_t place) const
      -> std::vector<IntegerRange> {
    return IntegersOf(
               component_->domains[place], WidthAt(place),
               is_signed_[place].value_or(false))
        .integers;
  }
  [[nodiscard]] auto WidthAt(std::size_t place) const -> std::uint32_t {
    return terms_->WidthOf(terms_->TermOf(component_->leaves[place]));
  }

  // The ties that tell values, and beside them, of values that all differ, that
  // each is more than the one before where nothing ties them but `sum`, which
  // adds them alike.
  [[nodiscard]] auto ForestOf(const Sum& sum) const -> Forest {
    const std::size_t count = component_->leaves.size();
    Forest out{
        .tied = std::vector<std::vector<Neighbour>>(count),
        .bounds = {},
        .strides = {},
        .in_turn = {},
        .holding = std::vector<bool>(component_->relations.size(), false)};
    for (const std::size_t relation : sum.relations) {
      out.holding[relation] = true;
    }
    for (std::size_t place = 0; place < count; ++place) {
      const std::vector<IntegerRange> integers = IntegersAt(place);
      out.bounds.push_back(Bounds(integers));
      out.strides.push_back(StrideOf(integers));
    }
    const auto add = [&](std::size_t from, std::size_t to,
                         const IntegerRange& apart) {
      out.tied[from].push_back({.place = to, .apart = apart});
      out.tied[to].push_back({.place = from, .apart = Times(apart, -1)});
    };
    EquivalenceClasses together(static_cast<std::uint32_t>(count));
    for (const auto& [places, tie] : ties_) {
      const auto& [from, to] = places;
      const auto& [apart, relations] = tie;
      const auto a = static_cast<std::uint32_t>(from);
      const auto b = static_cast<std::uint32_t>(to);
      if (together.LeaderOf(a) == together.LeaderOf(b)) {
        continue;
      }
      together.Join(a, b);
      const bool differ =
          std::ranges::find_first_of(sets_of_[from], sets_of_[to]) !=
          sets_of_[from].end();
      add(from, to,
          {.low = apart.low + (differ && apart.low == 0 ? 1 : 0),
           .high = apart.high - (differ && apart.high == 0 ? 1 : 0)});
      for (const std::size_t relation : relations) {
        out.holding[relation] = true;
      }
    }
    for (const std::vector<std::size_t>& set : differing_.sets) {
      const std::size_t first = set.front();
      if (!std::ranges::all_of(set, [&](std::size_t place) {
            return out.tied[place].empty() && sum.coefficients[place] != 0 &&
                   sum.coefficients[place] == sum.coefficients[first] &&
                   is_signed_[place] == is_signed_[first];
          })) {
        continue;
      }
      IntegerRange all = out.bounds[first];
      for (const std::size_t place : set) {
        all.low = std::min(all.low, out.bounds[place].low);
        all.high = std::max(all.high, out.bounds[place].high);
      }
      // Each may come to stand where any other does.
      Integer stride = 0;
      for (const std::size_t place : set) {
        stride = CommonDivisor(
            CommonDivisor(stride, out.strides[place]),
            out.bounds[place].low - all.low);
      }
      for (std::size_t i = 0; i < set.size(); ++i) {
        out.bounds[set[i]] = all;
        out.strides[set[i]] = stride;
        if (i != 0) {
          add(set[i - 1], set[i], {.low = 1, .high = all.high - all.low});
        }
      }
      out.in_turn.push_back(set);
    }
    if (out.in_turn.size() == differing_.sets.size()) {
      for (std::size_t i = 0; i < out.holding.size(); ++i) {
        out.holding[i] = out.holding[i] || differing_.only_differ[i];
      }
    }
    return out;
  }

  // The values tied to the one at `root`, told from there; none where two
  // cannot lie as they must, or lie further apart than a word tells.
  static auto TreeFrom(const Forest& forest, std::size_t root)
      -> std::optional<Tree> {
    constexpr Integer kMostSlack = std::numeric_limits<std::uint64_t>::max();
    std::vector<Step> steps{
        {.place = root, .from = std::nullopt, .plus = 0, .slack = 0}};
    // How far each lies past the one that tells it, the first past zero.
    std::vector<IntegerRange> past{forest.bounds[root]};
    Integer common = forest.strides[root];
    for (std::size_t i = 0; i < steps.size(); ++i) {
      const std::size_t place = steps[i].place;
      const std::optional<std::size_t> from = steps[i].from;
      const IntegerRange& here = forest.bounds[place];
      for (const auto& [next, apart] : forest.tied[place]) {
        if (from.has_value() && steps[*from].place == next) {
          continue;
        }
        const IntegerRange& there = forest.bounds[next];
        steps.push_back({.place = next, .from = i, .plus = 0, .slack = 0});
        past.push_back(
            {.low = std::max(apart.low, there.low - here.high),
             .high = std::min(apart.high, there.high - here.low)});
        common = CommonDivisor(common, forest.strides[next]);
      }
    }
    // Where each value has but one number, no slack is more than zero.
    const Integer stride = std::max<Integer>(common, 1);
    for (std::size_t i = 0; i < steps.size(); ++i) {
      Step& step = steps[i];
      Integer low = past[i].low;
      if (step.from.has_value()) {
        // It lies as far past that one as their least numbers do, or some times
        // `stride` more or less.
        const Integer over =
            (low - (forest.bounds[step.place].low -
                    forest.bounds[steps[*step.from].place].low)) %
            stride;
        low += over > 0 ? stride - over : -over;
      }
      if (low > past[i].high || past[i].high - low > kMostSlack) {
        return std::nullopt;
      }
      step.plus = low;
      step.slack = (past[i].high - low) / stride;
    }
    return Tree{.steps = std::move(steps), .stride = stride};
  }

  static auto WeighedBy(const Sum& sum, const Tree& tree) -> Weighed {
    Weighed out;
    for (const Step& step : tree.steps) {
      out.times.push_back(sum.coefficients[step.place] * tree.stride);
      out.at_zero.push_back(
          step.plus +
          (step.from.has_value() ? out.at_zero[*step.from] : Integer{0}));
    }
    for (std::size_t i = tree.steps.size(); i-- > 0;) {
      if (const auto from = tree.steps[i].from) {
        out.times[*from] += out.times[i];
      }
    }
    return out;
  }

  // How many ways there are to choose the slacks, each as large as it may be
  // while the others add nothing; none where the sum cannot be met.
  static auto SizeOf(const Sum& sum, std::span<const Tree> trees)
      -> std::optional<Size> {
    if (sum.sums.empty()) {
      return std::nullopt;
    }
    IntegerRange reached;
    std::vector<std::pair<Integer, Integer>> slacks;
    for (const Tree& tree : trees) {
      const Weighed weighed = WeighedBy(sum, tree);
      for (std::size_t i = 0; i < tree.steps.size(); ++i) {
        const Step& step = tree.steps[i];
        const Integer at_zero =
            sum.coefficients[step.place] * weighed.at_zero[i];
        const Integer added = weighed.times[i] * step.slack;
        reached.low += at_zero + std::min<Integer>(added, 0);
        reached.high += at_zero + std::max<Integer>(added, 0);
        slacks.emplace_back(weighed.times[i], step.slack);
      }
    }
    const IntegerRange sums = Bounds(sum.sums);
    const Integer room =
        std::min(sums.high - reached.low, reached.high - sums.low);
    if (room < 0) {
      return std::nullopt;
    }
    Size size;
    for (const auto& [times, slack] : slacks) {
      const Integer most =
          times == 0 ? slack
                     : std::min(slack, room / (times < 0 ? -times : times));
      int more = 0;
      size.part =
          std::frexp(size.part * (static_cast<double>(most) + 1), &more);
      size.exponent += more;
    }
    return size;
  }

  // The values told from wherever that leaves the fewest slacks, as far as
  // their sizes tell: from the least of values in order, say, where the sum is
  // to be little.
  auto BestLayoutOf(const Sum& sum) -> std::optional<Layout> {
    Layout out{.sum = &sum, .forest = ForestOf(sum), .trees = {}, .size = {}};
    const std::size_t count = component_->leaves.size();
    std::vector<bool> told(count, false);
    for (std::size_t place = 0; place < count; ++place) {
      if (told[place]) {
        continue;
      }
      auto tree = TreeFrom(out.forest, place);
      if (!tree.has_value()) {
        return std::nullopt;
      }
      for (const Step& step : tree->steps) {
        told[step.place] = true;
      }
      out.trees.push_back(*std::move(tree));
    }
    auto size = SizeOf(sum, out.trees);
    for (Tree& tree : out.trees) {
      const std::vector<Step> first = tree.steps;
      for (const Step& step : first | std::views::drop(1)) {
        if (!Spend(count)) {
          return std::nullopt;
        }
        auto other = TreeFrom(out.forest, step.place);
        if (!other.has_value()) {
          continue;
        }
        std::swap(tree, *other);
        const auto other_size = SizeOf(sum, out.trees);
        if (other_size.has_value() &&
            (!size.has_value() || *other_size < *size)) {
          size = other_size;
        } else {
          std::swap(tree, *other);
        }
      }
    }
    if (!size.has_value()) {
      return std::nullopt;
    }
    out.size = *size;
    return out;
  }

  auto Counted(Layout layout) -> std::optional<ValuesBySlacks> {
    std::vector<Value> values;
    std::vector<SumByBlocks::Summand> slacks;
    std::vector<std::size_t> place_of(component_->leaves.size(), 0);
    Integer at_zero = 0;
    Integer divides = 0;
    for (const Tree& tree : layout.trees) {
      const Weighed weighed = WeighedBy(*layout.sum, tree);
      const std::size_t first = values.size();
      for (std::size_t i = 0; i < tree.steps.size(); ++i) {
        const auto& [place, from, plus, slack] = tree.steps[i];
        at_zero += layout.sum->coefficients[place] * weighed.at_zero[i];
        const Integer times = slack == 0 ? Integer{0} : weighed.times[i];
        divides = CommonDivisor(divides, times);
        slacks.push_back({.most = slack, .times = times});
        place_of[place] = values.size();
        values.push_back(
            {.leaf = component_->leaves[place],
             .width = WidthAt(place),
             .from =
                 from.has_value() ? std::optional(first + *from) : std::nullopt,
             .plus = plus,
             .stride = tree.stride,
             .integers = IntegersAt(place)});
      }
    }
    divides = std::max<Integer>(divides, 1);
    for (SumByBlocks::Summand& slack : slacks) {
      slack.times /= divides;
    }
    auto sum = SumByBlocks::Of(
        slacks, QuotientsOf(layout.sum->sums, at_zero, divides), *budget_);
    if (!sum.has_value()) {
      return std::nullopt;
    }
    for (std::vector<std::size_t>& set : layout.forest.in_turn) {
      for (std::size_t& place : set) {
        place = place_of[place];
      }
    }
    return ValuesBySlacks(
        std::move(values), std::move(layout.forest.in_turn), *std::move(sum),
        std::move(layout.forest.holding));
  }

  const ConstraintTerms* terms_;
  const Component* component_;
  CountingBudget* budget_;
  DifferingValues differing_;
  // By value, how the relations taken add it; none where none does.
  std::vector<std::optional<bool>> is_signed_;
  // By value, those of `differing_.sets` it is in.
  std::vector<std::vector<std::size_t>> sets_of_;
  // By the places of the value it is from and the one it is to.
  std::map<std::pair<std::size_t, std::size_t>, Tie> ties_;
  std::vector<Sum> sums_;
};

ValuesBySlacks::ValuesBySlacks(
    std::vector<Value> values, std::vector<std::vector<std::size_t>> in_turn,
    SumByBlocks slacks, std::vector<bool> holding)
    : values_(std::move(values)),
      in_turn_(std::move(in_turn)),
      slacks_(std::move(slacks)),
      holding_(std::move(holding)),
      count_(slacks_.Count()) {
  for (const std::vector<std::size_t>& set : in_turn_) {
    for (std::size_t orders = 2; orders <= set.size(); ++orders) {
      count_ = count_ * Natural{orders};
    }
  }
}

auto ValuesBySlacks::Of(
    const ConstraintTerms& terms, TermFacts& facts, const Component& component,
    CountingBudget& budget) -> std::optional<ValuesBySlacks> {
  return Builder(terms, facts, component, budget).Build();
}

auto ValuesBySlacks::DrawOnce(
    DrawRng& rng, std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const
    -> OneDraw {
  SumByBlocks::OneDraw slacks = slacks_.DrawOnce(rng);
  const std::size_t words = slacks.words + values_.size();
  if (!slacks.numbers.has_value()) {
    return {.is_solution = false, .words = words};
  }
  std::vector<Integer>& integers = *slacks.numbers;
  for (std::size_t i = 0; i < values_.size(); ++i) {
    integers[i] = values_[i].plus + (integers[i] * values_[i].stride);
    if (const auto from = values_[i].from) {
      integers[i] += integers[*from];
    }
  }
  for (const std::vector<std::size_t>& set : in_turn_) {
    for (std::size_t i = set.size(); i > 1; --i) {
      std::swap(integers[set[i - 1]], integers[set[DrawBelow(rng, i)]]);
    }
  }
  for (std::size_t i = 0; i < values_.size(); ++i) {
    if (!Holds(values_[i].integers, integers[i])) {
      return {.is_solution = false, .words = words};
    }
  }
  for (std::size_t i = 0; i < values_.size(); ++i) {
    drawn.emplace_back(
        values_[i].leaf, static_cast<std::uint64_t>(integers[i]) &
                             value::LowBits(values_[i].width));
  }
  return {.is_solution = true, .words = words};
}

auto ValuesBySlacks::HeldBytes() const -> std::size_t {
  std::size_t bytes = slacks_.HeldBytes() + count_.HeldBytes() +
                      (holding_.size() / 8) + (values_.size() * sizeof(Value));
  for (const Value& value : values_) {
    bytes += value.integers.size() * sizeof(IntegerRange);
  }
  for (const std::vector<std::size_t>& set : in_turn_) {
    bytes +=
        sizeof(std::vector<std::size_t>) + (set.size() * sizeof(std::size_t));
  }
  return bytes;
}

}  // namespace lyra::runtime

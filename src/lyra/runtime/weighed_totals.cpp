#include "lyra/runtime/weighed_totals.hpp"

#include <algorithm>
#include <array>
#include <bit>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <numeric>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/distinct_values.hpp"
#include "lyra/runtime/equivalence_classes.hpp"
#include "lyra/runtime/exact_chance.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/relation_tree.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/sums_and_distances.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/ways_by_number.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

// A sum adds no more than this many units past its least, so that a power of a
// base is a few products and its error stays small.
constexpr std::uint32_t kUnitBits = 40;

// What multiplies the ways to put values in a block for each one more of them:
// putting `count` in `size` numbers in rising order, any of which may repeat,
// is a choice of `count` out of `size` and `count` less one.
auto StepsToFill(Integer size, std::size_t count) -> std::vector<double> {
  std::vector<double> steps;
  const double numbers = RoundedUp(static_cast<double>(size));
  for (std::size_t i = 0; i < count; ++i) {
    steps.push_back(
        size == 1 ? 1
                  : RoundedUp(
                        RoundedUp(numbers + static_cast<double>(i)) /
                        static_cast<double>(i + 1)));
  }
  return steps;
}

// No less than the sum of two counts, and exactly the one where the other is
// none: no draw may lie in a part that has nothing in it.
auto SumUp(double a, double b) -> double {
  return a == 0 || b == 0 ? a + b : RoundedUp(a + b);
}

// Calls `visit` for one value more told by a block, up to two and so on, after
// `told` of them, with how many, the ways to put them there, and the ways of
// that and all fewer together with those to tell the rest, which `after` has
// by how many are told.
template <class Visit>
void ForEachFill(
    std::span<const double> steps, std::span<const double> weights,
    std::span<const double> after, std::size_t told, const Visit& visit) {
  double here = 1;
  double all = 0;
  for (std::size_t i = told; i < weights.size() && weights[i] != 0; ++i) {
    here = RoundedUp(RoundedUp(here * steps[i - told]) * weights[i]);
    const double rest = after[i + 1];
    if (rest != 0) {
      all = SumUp(all, RoundedUp(here * rest));
    }
    visit(i + 1 - told, here, all);
  }
}

// The powers of a base above zero and at most one, no less than they are.
class Powers {
 public:
  explicit Powers(double base) : base_(base) {
    for (double& square : squares_) {
      square = base;
      base = base == 1 ? 1 : RoundedUp(base * base);
    }
  }
  [[nodiscard]] auto At(std::uint64_t exponent) const -> double {
    double power = 1;
    for (; exponent != 0 && base_ != 1; exponent &= exponent - 1) {
      power = RoundedUp(
          power *
          squares_.at(static_cast<std::size_t>(std::countr_zero(exponent))));
    }
    return power;
  }
  // One over the power, no less than it is.
  [[nodiscard]] auto OneOver(std::uint64_t exponent) const -> ScaledDouble {
    ScaledDouble power;
    if (base_ == 1) {
      return power;
    }
    ScaledDouble square;
    square.MultiplyUp(RoundedUp(1 / base_));
    for (; exponent != 0; exponent >>= 1U) {
      if ((exponent & 1U) != 0) {
        power.MultiplyUp(square);
      }
      square.MultiplyUp(ScaledDouble(square));
    }
    return power;
  }

 private:
  double base_;
  std::array<double, kUnitBits + 1> squares_{};
};

}  // namespace

auto WeighedTotals::Line::WaysToFill(std::size_t block, std::size_t told) const
    -> std::vector<double> {
  const std::size_t count = values.size();
  std::vector<double> out{0};
  ForEachFill(
      StepsToFill(blocks[block].size, count - told),
      std::span(weights).subspan(block * count, count),
      std::span(ways).subspan((block + 1) * (count + 1), count + 1), told,
      [&](std::size_t, double, double all) { out.push_back(all); });
  return out;
}

class WeighedTotals::Builder {
 public:
  Builder(
      const ConstraintTerms& terms, TermFacts& facts, CountingBudget& budget)
      : terms_(&terms), facts_(&facts), budget_(&budget) {
  }

  // Takes in the solutions of `of`, if it has any; false where this does not
  // count them.
  auto Add(const Case& of) -> bool {
    has_solutions_ = true;
    return Take(of) || !has_solutions_;
  }

  // What was taken in; none where there is no solution.
  auto Finish() && -> std::optional<WeighedTotals> {
    if (lists_.empty()) {
      return std::nullopt;
    }
    WeighedTotals out;
    std::int64_t unit = lists_.front().exponent;
    for (const ScaledDouble& lists : lists_) {
      unit = std::max(unit, lists.exponent);
    }
    double up_to = 0;
    for (const auto& [part, exponent] : lists_) {
      constexpr std::int64_t kLeastExponent = -1000;
      up_to = RoundedUp(
          up_to + std::ldexp(
                      part, static_cast<int>(
                                std::max(exponent - unit, kLeastExponent))));
      out.lists_.push_back(up_to);
    }
    out.unit_ = unit;
    constexpr int kDigits = 53;
    const std::int64_t shift = unit - kDigits;
    out.count_ =
        shift >= 0
            ? Natural{static_cast<std::uint64_t>(std::ldexp(up_to, kDigits))}
                  .ShiftedLeft(static_cast<std::uint32_t>(shift))
            : Natural{static_cast<std::uint64_t>(
                  std::ceil(std::ldexp(up_to, static_cast<int>(unit))))};
    out.problems_ = std::move(problems_);
    out.holding_ = std::move(all_holding_);
    out.is_as_fine_as_can_be_ = is_as_fine_as_can_be_;
    return out;
  }

 private:
  // Each further limit loses some of the draws, so with more than these few
  // would be kept.
  static constexpr std::size_t kMostLimits = 8;

  // Says that the case being taken in has no solution.
  auto HasNone() -> bool {
    has_solutions_ = false;
    return false;
  }

  auto Take(const Case& of) -> bool {
    component_ = &of.component;
    const SumsAndDistances relations(*terms_, *facts_, of.component);
    const std::size_t count = of.component.leaves.size();
    problem_ = {.fixed = of.fixed, .values = {}, .sums = {}, .lines = {}};
    holding_.assign(of.component.relations.size(), false);
    limits_.clear();
    lines_.clear();
    place_of_.assign(count, std::nullopt);
    if (!TakeValues(relations) || !TakeSums(relations)) {
      return false;
    }
    TakeLines(relations);
    return Narrow() && limits_.size() <= kMostLimits && Count();
  }

  // That what the values come to, each so many times, is no more than so much.
  struct Limit {
    std::vector<Integer> times;
    Integer most = 0;
    // How far past the least it can be that is, what a unit of that is, and how
    // many whole ones there are.
    Integer left = 0;
    Integer unit = 1;
    std::uint64_t units = 0;
  };
  // A line while it is laid out.
  struct Outline {
    Line line;
    // By how the values stand: the numbers that may tell each.
    std::vector<IntegerRange> spans;
  };
  // What the numbers of a line are parted into.
  struct Grid {
    std::vector<Block> blocks;
    // By the blocks and how many values one has already, what one more makes
    // the ways to put them there times.
    std::vector<double> steps;
    // By the blocks and the values, no fewer ways than any number there has:
    // none where no solution has the value there.
    std::vector<double> ways;
    // By the limits, and then the same: how many units past the least a value
    // adds at the least there.
    std::vector<std::vector<std::uint64_t>> units;
  };
  // What the weights of all lines come to for one base of each limit.
  struct ListsAndMean {
    ScaledDouble lists;
    // How many units past its least the limit asked about comes to on average.
    double mean = 0;
  };
  // A value that lies `gap` or more past the one before it in its line.
  struct After {
    std::size_t place = 0;
    Integer gap = 0;
  };

  [[nodiscard]] auto Spend(std::size_t words) -> bool {
    if (words > budget_->read) {
      budget_->read = 0;
      return false;
    }
    budget_->read -= words;
    return true;
  }

  // The values a sum adds or that must differ from others are drawn here, and
  // one of any others that nothing ties to those; every other one hangs from
  // one of them, with what ties it to that. False where one is tied to several.
  auto TakeValues(const SumsAndDistances& relations) -> bool {
    const std::size_t count = component_->leaves.size();
    std::vector<bool> is_drawn(count, false);
    for (const auto& sum : relations.Sums()) {
      for (std::size_t i = 0; i < count; ++i) {
        is_drawn[i] = is_drawn[i] || sum.coefficients[i] != 0;
      }
      for (const std::size_t relation : sum.relations) {
        holding_[relation] = true;
      }
    }
    for (const std::vector<std::size_t>& set : relations.Differing().sets) {
      for (const std::size_t place : set) {
        is_drawn[place] = true;
      }
    }
    // By the relations, those that say what hangs from what: all that are taken
    // in no other way and read a value not drawn here.
    EquivalenceClasses hanging(static_cast<std::uint32_t>(count));
    std::vector<std::optional<std::size_t>> hangs(component_->relations.size());
    for (std::size_t i = 0; i < hangs.size(); ++i) {
      if (holding_[i] || relations.Differing().only_differ[i]) {
        continue;
      }
      for (const LeafId leaf :
           facts_->ShapeOf(component_->relations[i]).leaves) {
        const std::size_t place = component_->PlaceOf(leaf);
        if (!is_drawn[place]) {
          hangs[i] = hangs[i].value_or(place);
          hanging.Join(
              static_cast<std::uint32_t>(*hangs[i]),
              static_cast<std::uint32_t>(place));
        }
      }
    }
    // By the leaders of what hangs together, the value it hangs from.
    std::vector<std::optional<std::size_t>> from(count);
    const auto from_of = [&](std::size_t place) -> std::optional<std::size_t>& {
      return from[hanging.LeaderOf(static_cast<std::uint32_t>(place))];
    };
    for (std::size_t i = 0; i < hangs.size(); ++i) {
      if (!hangs[i].has_value()) {
        continue;
      }
      for (const LeafId leaf :
           facts_->ShapeOf(component_->relations[i]).leaves) {
        const std::size_t place = component_->PlaceOf(leaf);
        if (is_drawn[place] && from_of(*hangs[i]).value_or(place) != place) {
          return false;
        }
        if (is_drawn[place]) {
          from_of(*hangs[i]) = place;
        }
      }
    }
    // By the values drawn, what hangs from each, itself among them.
    std::vector<std::vector<std::size_t>> with(count);
    for (std::size_t i = 0; i < count; ++i) {
      if (is_drawn[i]) {
        with[i].push_back(i);
        continue;
      }
      std::optional<std::size_t>& by = from_of(i);
      if (!by.has_value()) {
        by = i;
        is_drawn[i] = true;
      }
      with[*by].push_back(i);
    }
    std::vector<std::vector<std::size_t>> relations_of(count);
    for (std::size_t i = 0; i < hangs.size(); ++i) {
      if (hangs[i].has_value()) {
        relations_of[*from_of(*hangs[i])].push_back(i);
        holding_[i] = true;
      }
    }
    for (std::size_t i = 0; i < count; ++i) {
      if (is_drawn[i] &&
          !TakeValue(relations, i, std::move(with[i]), relations_of[i])) {
        return false;
      }
    }
    return true;
  }

  // Takes in the value at `place` with what hangs from it, the values `with`,
  // it among them, and the `relations` that tie them.
  auto TakeValue(
      const SumsAndDistances& sums, std::size_t place,
      std::vector<std::size_t> with, std::span<const std::size_t> relations)
      -> bool {
    std::ranges::sort(with);
    Value value{
        .leaf = component_->leaves[place],
        .width = sums.WidthAt(place),
        .integers = sums.IntegersAt(place),
        .past = std::nullopt};
    if (with.size() > 1) {
      Component past;
      for (const std::size_t each : with) {
        past.leaves.push_back(component_->leaves[each]);
        past.domains.push_back(component_->domains[each]);
      }
      for (const std::size_t relation : relations) {
        past.relations.push_back(component_->relations[relation]);
      }
      value.past = RelationTree::PastValue(
          *terms_, *facts_, past, past.PlaceOf(value.leaf),
          sums.IsSigned(place), *budget_);
      if (!value.past.has_value()) {
        return false;
      }
      value.integers = Intersection(value.integers, value.past->GivenNumbers());
    }
    if (value.integers.empty()) {
      return HasNone();
    }
    place_of_[place] = problem_.values.size();
    problem_.values.push_back(std::move(value));
    return true;
  }

  // Takes in the sums, and as limits what is not so whatever the values are;
  // false where one may be nothing.
  auto TakeSums(const SumsAndDistances& relations) -> bool {
    for (const auto& sum : relations.Sums()) {
      if (sum.sums.empty()) {
        return HasNone();
      }
      std::vector<Integer> times(problem_.values.size(), 0);
      IntegerRange possible;
      for (std::size_t i = 0; i < place_of_.size(); ++i) {
        if (!place_of_[i].has_value()) {
          continue;
        }
        times[*place_of_[i]] = sum.coefficients[i];
        const IntegerRange adds = Times(
            Bounds(problem_.values[*place_of_[i]].integers),
            sum.coefficients[i]);
        possible.low += adds.low;
        possible.high += adds.high;
      }
      const IntegerRange wanted = Bounds(sum.sums);
      if (wanted.high < possible.high) {
        limits_.push_back({.times = times, .most = wanted.high});
      }
      if (wanted.low > possible.low) {
        Limit& least =
            limits_.emplace_back(Limit{.times = times, .most = -wanted.low});
        for (Integer& each : least.times) {
          each = -each;
        }
      }
      problem_.sums.push_back(
          {.coefficients = std::move(times), .sums = sum.sums});
    }
    return true;
  }

  // Puts every value in a line: those that lie at least so far past each other
  // in one, as far as each has one before it and one after it, those that must
  // all differ in one of any order where the sums add them alike and nothing
  // else ties them, and every other one in a line of its own.
  void TakeLines(const SumsAndDistances& relations) {
    const std::size_t count = problem_.values.size();
    const DifferingValues& differing = relations.Differing();
    std::vector<std::vector<std::size_t>> sets;
    for (const std::vector<std::size_t>& set : differing.sets) {
      std::vector<std::size_t>& places = sets.emplace_back();
      for (const std::size_t place : set) {
        places.push_back(*place_of_[place]);
      }
    }
    const auto must_differ = [&](std::size_t a, std::size_t b) {
      return std::ranges::any_of(sets, [&](const auto& set) {
        return std::ranges::contains(set, a) && std::ranges::contains(set, b);
      });
    };
    // Whether unlike integers of them are unlike numbers too.
    const auto are_read_alike = [&](std::span<const std::size_t> set) {
      std::vector<IntegerRange> bounds;
      for (const std::size_t place : set) {
        bounds.push_back(Bounds(problem_.values[place].integers));
      }
      return AreReadAlike(bounds, problem_.values[set.front()].width);
    };
    std::vector<std::optional<After>> after(count);
    std::vector<bool> is_after(count, false);
    EquivalenceClasses together(static_cast<std::uint32_t>(count));
    const auto follow = [&](std::size_t before, std::size_t next, Integer gap) {
      const auto a = static_cast<std::uint32_t>(before);
      const auto b = static_cast<std::uint32_t>(next);
      if (after[before].has_value() || is_after[next] ||
          together.LeaderOf(a) == together.LeaderOf(b)) {
        return false;
      }
      together.Join(a, b);
      after[before] = {
          .place = next,
          .gap = gap + (gap == 0 && must_differ(before, next) ? 1 : 0)};
      is_after[next] = true;
      return true;
    };
    // A distance between two values drawn here, as far as it says anything.
    struct Apart {
      std::size_t from = 0;
      std::size_t to = 0;
      std::optional<Integer> least;
      std::optional<Integer> most;
      std::span<const std::size_t> relations;
    };
    std::vector<Apart> distances;
    for (const auto& [places, distance] : relations.Distances()) {
      const auto from = place_of_[places.first];
      const auto to = place_of_[places.second];
      if (!from.has_value() || !to.has_value()) {
        continue;
      }
      const IntegerRange a = Bounds(problem_.values[*from].integers);
      const IntegerRange b = Bounds(problem_.values[*to].integers);
      const auto [low, high] = distance.apart;
      distances.push_back(
          {.from = *from,
           .to = *to,
           .least = low > b.low - a.high ? std::optional(low) : std::nullopt,
           .most = high < b.high - a.low ? std::optional(high) : std::nullopt,
           .relations = distance.relations});
    }
    for (const Apart& apart : distances) {
      const bool rises =
          apart.least.has_value() && follow(apart.from, apart.to, *apart.least);
      if (!rises && apart.most.has_value()) {
        follow(apart.to, apart.from, -*apart.most);
      }
    }

    std::vector<bool> in_any_order(count, false);
    std::size_t sets_told = 0;
    for (const std::vector<std::size_t>& set : sets) {
      const std::size_t first = set.front();
      const bool stand_alone = std::ranges::all_of(set, [&](std::size_t place) {
        return !after[place].has_value() && !is_after[place] &&
               !in_any_order[place] &&
               std::ranges::all_of(problem_.sums, [&](const Sum& sum) {
                 return sum.coefficients[place] == sum.coefficients[first];
               });
      });
      if (!stand_alone || !are_read_alike(set)) {
        continue;
      }
      ++sets_told;
      for (const std::size_t place : set) {
        in_any_order[place] = true;
      }
      AddLine(set, std::vector<Integer>(set.size(), 1), true);
    }
    // Where each value of the other lines stands.
    struct Standing {
      std::size_t line = 0;
      std::size_t at = 0;

      auto operator<=>(const Standing&) const = default;
    };
    std::vector<Standing> standing(count);
    for (std::size_t first = 0; first < count; ++first) {
      if (is_after[first] || in_any_order[first]) {
        continue;
      }
      std::vector<std::size_t> values;
      std::vector<Integer> gaps;
      for (std::optional<After> next = After{.place = first, .gap = 0};
           next.has_value(); next = after[next->place]) {
        standing[next->place] = {.line = lines_.size(), .at = values.size()};
        values.push_back(next->place);
        gaps.push_back(next->gap);
      }
      AddLine(std::move(values), gaps, false);
    }

    // Whether where they stand makes `b` lie at least `gap` past `a`.
    const auto lies_past = [&](std::size_t a, std::size_t b, Integer gap) {
      if (in_any_order[a] || in_any_order[b] ||
          standing[a].line != standing[b].line ||
          standing[a].at >= standing[b].at) {
        return false;
      }
      const std::vector<Integer>& at_zero =
          lines_[standing[a].line].line.at_zero;
      return at_zero[standing[b].at] - at_zero[standing[a].at] >= gap;
    };
    for (const Apart& apart : distances) {
      if ((!apart.least.has_value() ||
           lies_past(apart.from, apart.to, *apart.least)) &&
          (!apart.most.has_value() ||
           lies_past(apart.to, apart.from, -*apart.most))) {
        for (const std::size_t relation : apart.relations) {
          holding_[relation] = true;
        }
      }
    }
    for (std::vector<std::size_t>& set : sets) {
      if (in_any_order[set.front()] || !are_read_alike(set)) {
        continue;
      }
      std::ranges::sort(
          set, {}, [&](std::size_t place) { return standing[place]; });
      sets_told += std::ranges::adjacent_find(
                       set,
                       [&](std::size_t a, std::size_t b) {
                         return !lies_past(a, b, 1);
                       }) == set.end()
                       ? 1U
                       : 0U;
    }
    if (sets_told == sets.size()) {
      for (std::size_t i = 0; i < holding_.size(); ++i) {
        holding_[i] = holding_[i] || differing.only_differ[i];
      }
    }
  }

  // Adds a line of `values`, each but the first lying its one of `gaps` or more
  // past the one before.
  void AddLine(
      std::vector<std::size_t> values, std::span<const Integer> gaps,
      bool in_any_order) {
    // What a value may be where it stands, before what the others say.
    const auto numbers_at = [&](std::size_t at) {
      if (!in_any_order) {
        return Bounds(problem_.values[values[at]].integers);
      }
      IntegerRange all = Bounds(problem_.values[values.front()].integers);
      for (const std::size_t value : values) {
        const IntegerRange own = Bounds(problem_.values[value].integers);
        all = {
            .low = std::min(all.low, own.low),
            .high = std::max(all.high, own.high)};
      }
      return all;
    };
    const Integer first = numbers_at(0).low;
    Integer stride = 0;
    for (const std::size_t value : values) {
      const std::vector<IntegerRange>& own = problem_.values[value].integers;
      stride = CommonDivisor(stride, StrideOf(own));
      // Each may come to stand where any other does.
      stride =
          CommonDivisor(stride, in_any_order ? own.front().low - first : 0);
    }
    stride = std::max<Integer>(stride, 1);
    Outline out;
    Integer at_zero = first;
    for (std::size_t i = 0; i < values.size(); ++i) {
      const IntegerRange numbers = numbers_at(i);
      if (i != 0) {
        // The least that is far enough past the last and may be the value's.
        const Integer far_enough = at_zero + gaps[i];
        at_zero = numbers.low +
                  (CeilingOf(far_enough - numbers.low, stride) * stride);
      }
      out.line.at_zero.push_back(at_zero);
      out.spans.push_back(DividedBy(
          {.low = numbers.low - at_zero, .high = numbers.high - at_zero},
          stride));
    }
    out.line.values = std::move(values);
    out.line.in_any_order = in_any_order;
    out.line.stride = stride;
    lines_.push_back(std::move(out));
  }

  // How much the value standing `at` in `line` adds to `limit` for each number
  // more.
  static auto TimesAt(const Limit& limit, const Line& line, std::size_t at)
      -> Integer {
    return limit.times[line.values[at]] * line.stride;
  }

  // Takes from the numbers that may tell each value those the others of its
  // line or a limit leave no solution with; false where none is left, or it
  // takes too long.
  auto Narrow() -> bool {
    if (!NarrowByLines() || !WeighLimits()) {
      return HasNone();
    }
    for (const Limit& limit : limits_) {
      for (Outline& outline : lines_) {
        if (!NarrowByLimit(limit, outline)) {
          return false;
        }
      }
    }
    if (!NarrowByLines() || !WeighLimits()) {
      return HasNone();
    }
    std::erase_if(limits_, [&](const Limit& limit) {
      Integer most = 0;
      for (const auto& [line, spans] : lines_) {
        for (std::size_t i = 0; i < spans.size(); ++i) {
          const Integer times = TimesAt(limit, line, i);
          most += (times < 0 ? -times : times) * (spans[i].high - spans[i].low);
        }
      }
      return most <= limit.left;
    });
    return true;
  }
  auto NarrowByLines() -> bool {
    return std::ranges::all_of(lines_, [](Outline& outline) {
      std::vector<IntegerRange>& spans = outline.spans;
      for (std::size_t i = 1; i < spans.size(); ++i) {
        spans[i].low = std::max(spans[i].low, spans[i - 1].low);
      }
      for (std::size_t i = spans.size() - 1; i > 0; --i) {
        spans[i - 1].high = std::min(spans[i - 1].high, spans[i].high);
      }
      return std::ranges::all_of(spans, [](const IntegerRange& span) {
        return span.low <= span.high;
      });
    });
  }
  // Works out what each limit leaves past the least; false where it leaves none
  // even of that.
  auto WeighLimits() -> bool {
    return std::ranges::all_of(limits_, [&](Limit& limit) {
      limit.left = limit.most;
      for (const auto& [line, spans] : lines_) {
        for (std::size_t i = 0; i < spans.size(); ++i) {
          limit.left -= limit.times[line.values[i]] * line.at_zero[i];
          limit.left -= Times(spans[i], TimesAt(limit, line, i)).low;
        }
      }
      if (limit.left < 0) {
        return false;
      }
      limit.unit =
          CeilingOf(std::max<Integer>(limit.left, 1), Integer{1} << kUnitBits);
      limit.units = static_cast<std::uint64_t>(limit.left / limit.unit);
      return true;
    });
  }
  // A value a limit counts up makes those after it, which are no less, add as
  // much too, and one it counts down those before it.
  auto NarrowByLimit(const Limit& limit, Outline& outline) -> bool {
    auto& [line, spans] = outline;
    const std::size_t count = spans.size();
    constexpr std::size_t kHalvings = 64;
    if (!Spend(count * count * kHalvings)) {
      return false;
    }
    std::vector<Integer> times;
    for (std::size_t i = 0; i < count; ++i) {
      times.push_back(TimesAt(limit, line, i));
    }
    const std::vector<IntegerRange> were = spans;
    const auto fits_below = [&](std::size_t at, Integer number) {
      Integer adds = 0;
      for (std::size_t i = at; i < count; ++i) {
        if (times[i] > 0) {
          adds += times[i] * std::max<Integer>(number - were[i].low, 0);
        }
      }
      return adds <= limit.left;
    };
    const auto fits_above = [&](std::size_t at, Integer number) {
      Integer adds = 0;
      for (std::size_t i = 0; i <= at; ++i) {
        if (times[i] < 0) {
          adds -= times[i] * std::max<Integer>(were[i].high - number, 0);
        }
      }
      return adds <= limit.left;
    };
    for (std::size_t i = 0; i < count; ++i) {
      auto& [low, high] = spans[i];
      if (!fits_below(i, high)) {
        // The least fits, since it adds nothing.
        Integer fits = low;
        while (high - fits > 1) {
          const Integer middle = fits + ((high - fits) / 2);
          (fits_below(i, middle) ? fits : high) = middle;
        }
        high = fits;
      }
      if (!fits_above(i, low)) {
        Integer fits = were[i].high;
        while (fits - low > 1) {
          const Integer middle = low + ((fits - low) / 2);
          (fits_above(i, middle) ? fits : low) = middle;
        }
        low = fits;
      }
      if (low > high) {
        return HasNone();
      }
    }
    return true;
  }

  // Parts the numbers of `outline` into no more than about `about` blocks, more
  // where its values may be numbers with others between them or have many
  // unlike leasts.
  //
  // A value is told to about the length of a block, so a block is as long as
  // some share of how far it lies past the least a value may be, or short of
  // the most where a limit counts it down: what is not told of all the values
  // together is then that share of a limit, however unlike they are in how much
  // they add.
  [[nodiscard]] auto BlocksOf(const Outline& outline, std::size_t about) const
      -> std::vector<Block> {
    const auto& [line, spans] = outline;
    const std::size_t count = spans.size();
    const IntegerRange whole{
        .low = spans.front().low, .high = spans.back().high};
    std::set<Integer> starts;
    std::set<Integer> ends;
    for (std::size_t i = 0; i < count; ++i) {
      starts.insert(spans[i].low);
      if (std::ranges::any_of(limits_, [&](const Limit& limit) {
            return TimesAt(limit, line, i) < 0;
          })) {
        ends.insert(spans[i].high);
      }
    }
    const std::size_t doublings =
        std::max<std::size_t>(NaturalOf(whole.high - whole.low).BitLength(), 1);
    const auto shares = static_cast<Integer>(std::max<std::size_t>(
        about / ((starts.size() + ends.size()) * doublings), 1));
    const auto size_from = [&](Integer low) {
      Integer size = (low - *std::prev(starts.upper_bound(low))) / shares;
      if (const auto end = ends.lower_bound(low); end != ends.end()) {
        size = std::min(size, (*end - low) / (shares + 1));
      }
      return std::max<Integer>(size, 1);
    };

    std::vector<Integer> edges;
    const auto add_edge_at = [&](Integer edge) {
      if (whole.low < edge && edge <= whole.high) {
        edges.push_back(edge);
      }
    };
    for (const Integer start : starts) {
      add_edge_at(start);
    }
    for (const Integer end : ends) {
      add_edge_at(end + 1);
    }
    const auto add_edge = [&](std::size_t at, Integer number) {
      add_edge_at(CeilingOf(number - line.at_zero[at], line.stride));
    };
    for (std::size_t i = 0; i < count; ++i) {
      const std::vector<IntegerRange>& integers =
          problem_.values[line.values[i]].integers;
      if (integers.size() * count > about / 4) {
        continue;
      }
      for (const auto& [low, high] : integers) {
        add_edge(i, low);
        add_edge(i, high + 1);
      }
    }
    std::ranges::sort(edges);
    edges.push_back(whole.high + 1);
    std::vector<Block> out;
    Integer low = whole.low;
    for (const Integer edge : edges) {
      while (low < edge) {
        const Integer here = std::min(size_from(low), edge - low);
        out.push_back({.low = low, .size = here});
        low += here;
      }
    }
    return out;
  }

  // Works out what the values of `outline` have in each block of `out`.
  void FillGrid(const Outline& outline, Grid& out) const {
    const auto& [line, spans] = outline;
    const std::size_t count = spans.size();
    const std::size_t blocks = out.blocks.size();
    out.ways.assign(blocks * count, 0);
    out.units.assign(
        limits_.size(), std::vector<std::uint64_t>(blocks * count, 0));
    for (std::size_t block = 0; block < blocks; ++block) {
      std::ranges::copy(
          StepsToFill(out.blocks[block].size, count),
          std::back_inserter(out.steps));
      // The numbers of the block each value may have, and what those say the
      // others add at the least.
      const IntegerRange here{
          .low = out.blocks[block].low,
          .high = out.blocks[block].low + out.blocks[block].size - 1};
      for (std::size_t i = 0; i < count; ++i) {
        const IntegerRange both{
            .low = std::max(here.low, spans[i].low),
            .high = std::min(here.high, spans[i].high)};
        if (both.low <= both.high) {
          out.ways[(block * count) + i] = MostWays(line, i, both);
        }
      }
      for (std::size_t of = 0; of < limits_.size(); ++of) {
        const Limit& limit = limits_[of];
        std::vector<Integer> own(count, 0);
        // What the values after each add at the least, and those before it.
        std::vector<Integer> others(count, 0);
        Integer forced = 0;
        for (std::size_t i = count; i-- > 0;) {
          const Integer times = TimesAt(limit, line, i);
          others[i] += forced;
          if (times > 0) {
            own[i] = times * std::max<Integer>(here.low - spans[i].low, 0);
            forced += own[i];
          }
        }
        forced = 0;
        for (std::size_t i = 0; i < count; ++i) {
          const Integer times = TimesAt(limit, line, i);
          others[i] += forced;
          if (times < 0) {
            own[i] = -times * std::max<Integer>(spans[i].high - here.high, 0);
            forced += own[i];
          }
        }
        for (std::size_t i = 0; i < count; ++i) {
          const std::size_t at = (block * count) + i;
          if (own[i] + others[i] > limit.left) {
            out.ways[at] = 0;
          } else {
            out.units[of][at] = static_cast<std::uint64_t>(own[i] / limit.unit);
          }
        }
      }
    }
  }

  // No fewer than the ways of what hangs from the value standing `at`,
  // whichever that is, at any of `numbers`; none where it may be none of them.
  [[nodiscard]] auto MostWays(
      const Line& line, std::size_t at, IntegerRange numbers) const -> double {
    const IntegerRange integers{
        .low = line.at_zero[at] + (numbers.low * line.stride),
        .high = line.at_zero[at] + (numbers.high * line.stride)};
    const auto of = [&](const Value& value) -> double {
      const auto range = std::ranges::lower_bound(
          value.integers, integers.low, {}, &IntegerRange::high);
      if (range == value.integers.end() || range->low > integers.high) {
        return 0;
      }
      return value.past.has_value()
                 ? RoundedUp(value.past->MostWaysPast(integers))
                 : 1;
    };
    if (!line.in_any_order) {
      return of(problem_.values[line.values[at]]);
    }
    double most = 0;
    for (const std::size_t value : line.values) {
      most = std::max(most, of(problem_.values[value]));
    }
    return most;
  }

  // Works out the weights of `line` where its numbers are parted as `grid` says
  // and each limit's base is one of `bases`, adding what they say to `out`;
  // false where no list has any or they pass what a double holds.
  //
  // The ways to tell the values left are worked out from the last value to the
  // first, and each value's weights are over what those past it come to, so
  // that they stay near one however many values there are (as Rabiner scales
  // the steps of a hidden Markov model, Proceedings of the IEEE 77, 1989).
  auto Weigh(
      Line& line, const Grid& grid, std::span<const Powers> bases,
      std::optional<std::size_t> limit, ListsAndMean& out) -> bool {
    const std::size_t count = line.values.size();
    const std::size_t blocks = grid.blocks.size();
    const std::size_t row = count + 1;
    line.weights = grid.ways;
    line.ways.assign((blocks + 1) * row, 0);
    for (std::size_t block = 0; block <= blocks; ++block) {
      line.ways[(block * row) + count] = 1;
    }
    // The same ways, each times what it adds to the limit asked about.
    std::vector<double> added(limit.has_value() ? line.ways.size() : 0, 0);
    for (std::size_t told = count; told-- > 0;) {
      int power = 0;
      std::frexp(line.ways[told + 1], &power);
      out.lists.exponent += power;
      const double scale = std::ldexp(1.0, -power);
      for (std::size_t block = blocks; block-- > 0;) {
        const std::size_t first = block * count;
        const std::size_t here = (block * row) + told;
        double& weight = line.weights[first + told];
        if (weight != 0) {
          for (std::size_t of = 0; of < bases.size(); ++of) {
            weight =
                RoundedUp(weight * bases[of].At(grid.units[of][first + told]));
          }
          weight = RoundedUp(weight * scale);
        }
        const std::span<const double> after =
            std::span(line.ways).subspan((block + 1) * row, row);
        double adds = 0;
        double units = 0;
        double ways = 0;
        ForEachFill(
            std::span(grid.steps).subspan(first, count),
            std::span(line.weights).subspan(first, count), after, told,
            [&](std::size_t more, double of_block, double all_so_far) {
              ways = all_so_far;
              if (limit.has_value()) {
                units += static_cast<double>(
                    grid.units[*limit][first + told + more - 1]);
                adds += of_block * (added[((block + 1) * row) + told + more] +
                                    (units * after[told + more]));
              }
            });
        line.ways[here] = SumUp(after[told], ways);
        if (limit.has_value()) {
          added[here] = added[here + row] + adds;
        }
      }
      if (line.ways[told] == 0) {
        return HasNone();
      }
      if (!std::isfinite(line.ways[told])) {
        return false;
      }
    }
    out.lists.MultiplyUp(line.ways.front());
    out.mean += limit.has_value() ? added.front() / line.ways.front() : 0;
    return true;
  }

  // Every line in blocks; none where there are more of them than may be weighed
  // or kept.
  [[nodiscard]] auto GridsOf(std::size_t about) const
      -> std::optional<std::vector<Grid>> {
    std::vector<Grid> grids;
    for (const Outline& outline : lines_) {
      grids.emplace_back().blocks = BlocksOf(outline, about);
    }
    if (WordsToWeigh(grids) > budget_->read ||
        WordsKept(grids) > budget_->kept) {
      return std::nullopt;
    }
    for (std::size_t i = 0; i < lines_.size(); ++i) {
      FillGrid(lines_[i], grids[i]);
    }
    return grids;
  }
  // The words weighing every line in its blocks reads.
  [[nodiscard]] auto WordsToWeigh(std::span<const Grid> grids) const
      -> std::size_t {
    // What a weight takes beside the ways it counts in.
    constexpr std::size_t kToAPower = 8;
    std::size_t words = 0;
    for (std::size_t i = 0; i < lines_.size(); ++i) {
      const std::size_t count = lines_[i].spans.size();
      words += grids[i].blocks.size() * count *
               (((count + 1) / 2) + 1 + (kToAPower * limits_.size()));
    }
    return words;
  }
  [[nodiscard]] auto WordsKept(std::span<const Grid> grids) const
      -> std::size_t {
    std::size_t words = 0;
    for (std::size_t i = 0; i < lines_.size(); ++i) {
      words += grids[i].blocks.size() * ((2 * lines_[i].spans.size()) + 3);
    }
    return words;
  }

  // Finds each limit's base, and counts every line with them.
  auto Count() -> bool {
    const auto bases = Tune();
    if (!bases.has_value()) {
      return false;
    }
    // With as many for each value as there are doublings in how far it reaches,
    // the share of a limit that is not told is as small as there are many
    // values; more blocks lose fewer draws.
    constexpr std::size_t kFewestBlocks = 1024;
    constexpr std::size_t kBlocksToAValue = 32;
    constexpr std::size_t kTooFewBlocks = 64;
    std::size_t about =
        std::max(problem_.values.size() * kBlocksToAValue, kFewestBlocks);
    std::optional<std::vector<Grid>> grids = GridsOf(about);
    while (!grids.has_value()) {
      is_as_fine_as_can_be_ = false;
      about /= 2;
      if (about < kTooFewBlocks) {
        return false;
      }
      grids = GridsOf(about);
    }
    if (!Spend(WordsToWeigh(*grids))) {
      return false;
    }
    budget_->kept -= WordsKept(*grids);
    ListsAndMean weighed;
    for (std::size_t at = 0; at < lines_.size(); ++at) {
      Outline& outline = lines_[at];
      Grid& grid = (*grids)[at];
      if (!Weigh(outline.line, grid, *bases, std::nullopt, weighed)) {
        return false;
      }
      if (outline.line.in_any_order) {
        for (std::size_t i = 2; i <= outline.line.values.size(); ++i) {
          weighed.lists.MultiplyUp(static_cast<double>(i));
        }
      }
      outline.line.blocks = std::move(grid.blocks);
      problem_.lines.push_back(std::move(outline.line));
    }
    for (std::size_t i = 0; i < limits_.size(); ++i) {
      weighed.lists.MultiplyUp((*bases)[i].OneOver(limits_[i].units));
    }
    lists_.push_back(weighed.lists);
    problems_.push_back(std::move(problem_));
    all_holding_.push_back(std::move(holding_));
    return true;
  }

  // The base of each limit's weight, one over one more than a number at which
  // what the values add comes to the limit on average: with less many draws add
  // more than it, with more few come near it, and either way few are kept. How
  // far the average is from the limit is the slope of a function with one least
  // value, so the numbers are found one after another by halving, each again as
  // the others move.
  auto Tune() -> std::optional<std::vector<Powers>> {
    constexpr std::size_t kBlocks = 256;
    constexpr std::size_t kMostRounds = 4;
    constexpr std::size_t kMostHalvings = 12;
    const std::optional<std::vector<Grid>> grids = GridsOf(kBlocks);
    if (!grids.has_value()) {
      return std::nullopt;
    }
    std::vector<double> numbers(limits_.size(), 0);
    std::vector<Powers> bases(limits_.size(), Powers(1));
    const auto count = static_cast<double>(problem_.values.size());
    for (std::size_t round = 0; round < kMostRounds; ++round) {
      bool has_moved = false;
      for (std::size_t i = 0; i < limits_.size(); ++i) {
        const auto units = static_cast<double>(limits_[i].units);
        const double close = std::max(units / (4 * std::sqrt(count)), 0.25);
        // How far past the limit the average lies; none where that is not told.
        const auto past_limit = [&](double number) -> std::optional<double> {
          numbers[i] = number;
          bases[i] = Powers(1 / (1 + number));
          if (!Spend(WordsToWeigh(*grids))) {
            return std::nullopt;
          }
          ListsAndMean weighed;
          for (std::size_t line = 0; line < lines_.size(); ++line) {
            Line scratch;
            scratch.values = lines_[line].line.values;
            if (!Weigh(scratch, (*grids)[line], bases, i, weighed)) {
              return std::nullopt;
            }
          }
          return weighed.mean - units;
        };
        double number = numbers[i];
        std::optional<double> past = past_limit(number);
        if (!past.has_value()) {
          return std::nullopt;
        }
        if (std::abs(*past) < close || (*past <= 0 && number == 0)) {
          continue;
        }
        has_moved = true;
        double low = 0;
        double high = number;
        if (*past > 0) {
          high = std::max(2 * number, count / std::max(units, 1.0));
          low = number;
          while ((past = past_limit(high)).value_or(0) > close) {
            low = high;
            high *= 2;
          }
          if (!past.has_value()) {
            return std::nullopt;
          }
        }
        for (std::size_t halving = 0;
             halving < kMostHalvings && std::abs(*past) >= close; ++halving) {
          number = low + ((high - low) / 2);
          past = past_limit(number);
          if (!past.has_value()) {
            return std::nullopt;
          }
          (*past > 0 ? low : high) = number;
        }
      }
      if (!has_moved || limits_.size() == 1) {
        break;
      }
    }
    return bases;
  }

  const ConstraintTerms* terms_;
  TermFacts* facts_;
  CountingBudget* budget_;
  // The case being taken in.
  const Component* component_ = nullptr;
  Problem problem_;
  std::vector<bool> holding_;
  // By the values of the component, where each that is drawn here stands among
  // those of the problem.
  std::vector<std::optional<std::size_t>> place_of_;
  std::vector<Limit> limits_;
  std::vector<Outline> lines_;
  bool has_solutions_ = true;

  bool is_as_fine_as_can_be_ = true;
  std::vector<Problem> problems_;
  std::vector<ScaledDouble> lists_;
  std::vector<std::vector<bool>> all_holding_;
};

auto WeighedTotals::Of(
    const ConstraintTerms& terms, TermFacts& facts, std::span<const Case> cases,
    CountingBudget& budget) -> std::optional<WeighedTotals> {
  Builder builder(terms, facts, budget);
  if (!std::ranges::all_of(
          cases, [&](const Case& of) { return builder.Add(of); })) {
    return std::nullopt;
  }
  return std::move(builder).Finish();
}

auto WeighedTotals::DrawLine(
    const Line& line, std::span<const Value> values, DrawRng& rng,
    std::span<Integer> integers, ExactChance& kept, std::size_t& words)
    -> bool {
  const std::size_t count = line.values.size();
  const std::size_t blocks = line.blocks.size();
  std::size_t from = 0;
  for (std::size_t told = 0; told < count;) {
    // The ways left fall from a block to the next by those that start there.
    const std::size_t from_last = DrawPart(
        rng, blocks - from,
        [&](std::size_t i) { return line.WaysFrom(blocks - 1 - i, told); });
    const std::size_t block = blocks - 1 - from_last;
    kept.Times(line.WaysFrom(from, told));
    kept.DivideByDistance(
        line.WaysFrom(block + 1, told), line.WaysFrom(block, told));

    const std::vector<double> fills = line.WaysToFill(block, told);
    const std::size_t more =
        1 + DrawPart(rng, fills.size() - 1, [&](std::size_t i) {
          return fills[i + 1];
        });
    kept.Times(fills.back());
    kept.DivideByDistance(fills[more - 1], fills[more]);
    words +=
        fills.size() + static_cast<std::size_t>(std::bit_width(blocks - from));

    // As many of the numbers, with as many more beside them as may repeat, in
    // rising order; taken so, any of them are as likely as any others (Floyd).
    const auto& [low, size] = line.blocks[block];
    std::vector<Integer> places;
    for (std::size_t i = 0; i < more; ++i) {
      const Integer last = size + static_cast<Integer>(i) - 1;
      const Integer place = IntegerBelow(rng, last + 1);
      places.push_back(std::ranges::contains(places, place) ? last : place);
      kept.Times(static_cast<std::uint64_t>(last + 1));
      kept.DivideBy(i + 1);
    }
    std::ranges::sort(places);
    for (std::size_t i = 0; i < more; ++i) {
      integers[line.values[told + i]] =
          line.at_zero[told + i] +
          (line.stride * (low + places[i] - static_cast<Integer>(i)));
    }
    told += more;
    from = block + 1;
  }
  if (line.in_any_order) {
    for (std::size_t i = count; i > 1; --i) {
      kept.Times(static_cast<std::uint64_t>(i));
      std::swap(
          integers[line.values[i - 1]],
          integers[line.values[DrawBelow(rng, i)]]);
    }
  }
  return std::ranges::all_of(line.values, [&](std::size_t value) {
    return Holds(values[value].integers, integers[value]);
  });
}

auto WeighedTotals::DrawOnce(
    DrawRng& rng, std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const
    -> OneDraw {
  OneDraw out;
  // As often as there are lists over what the draw's chance was.
  ExactChance kept;
  const std::size_t at =
      DrawPart(rng, lists_.size(), [&](std::size_t i) { return lists_[i]; });
  kept.DivideByDistance(at == 0 ? 0 : lists_[at - 1], lists_[at]);
  kept.MultiplyByPowerOfTwo(-unit_);

  const Problem& problem = problems_[at];
  std::vector<Integer> integers(problem.values.size(), 0);
  out.words = integers.size();
  for (const Line& line : problem.lines) {
    if (!DrawLine(line, problem.values, rng, integers, kept, out.words)) {
      return out;
    }
  }
  for (const Sum& sum : problem.sums) {
    const Integer added = std::inner_product(
        integers.begin(), integers.end(), sum.coefficients.begin(), Integer{0});
    if (!Holds(sum.sums, added)) {
      return out;
    }
  }
  for (std::size_t i = 0; i < integers.size(); ++i) {
    if (problem.values[i].past.has_value()) {
      kept.Times(problem.values[i].past->WaysPast(integers[i]));
    }
  }
  if (!kept.Happens(rng)) {
    return out;
  }
  out.is_solution = true;
  std::ranges::copy(problem.fixed, std::back_inserter(drawn));
  for (std::size_t i = 0; i < integers.size(); ++i) {
    const Value& value = problem.values[i];
    drawn.emplace_back(
        value.leaf,
        static_cast<std::uint64_t>(integers[i]) & value::LowBits(value.width));
    if (value.past.has_value()) {
      out.words += value.past->DrawPast(integers[i], rng, drawn);
    }
  }
  return out;
}

auto WeighedTotals::HeldBytes() const -> std::size_t {
  std::size_t bytes = count_.HeldBytes() + (lists_.size() * sizeof(double));
  for (const std::vector<bool>& holding : holding_) {
    bytes += holding.size() / 8;
  }
  for (const auto& [fixed, values, sums, lines] : problems_) {
    bytes += sizeof(Problem) + (fixed.size() * sizeof(fixed.front()));
    for (const Value& value : values) {
      bytes += sizeof(Value) + (value.integers.size() * sizeof(IntegerRange)) +
               (value.past.has_value() ? value.past->HeldBytes() : 0);
    }
    for (const Sum& sum : sums) {
      bytes += sizeof(Sum) + (sum.coefficients.size() * sizeof(Integer)) +
               (sum.sums.size() * sizeof(IntegerRange));
    }
    for (const Line& line : lines) {
      bytes += sizeof(Line) +
               (line.values.size() * (sizeof(std::size_t) + sizeof(Integer))) +
               (line.blocks.size() * sizeof(Block)) +
               ((line.weights.size() + line.ways.size()) * sizeof(double));
    }
  }
  return bytes;
}

}  // namespace lyra::runtime

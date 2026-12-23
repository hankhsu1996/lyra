#include "tests/framework/legal_draws.hpp"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <map>
#include <optional>
#include <ranges>
#include <set>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "tests/framework/chi_squared.hpp"
#include "tests/framework/random_class.hpp"

namespace lyra::test {

namespace {

using Assignments = std::vector<Assignment>;

auto Contains(VariableSet set, std::size_t v) -> bool {
  return ((set >> v) & 1U) != 0;
}
auto Only(int v) -> VariableSet {
  return VariableSet{1} << static_cast<unsigned>(v);
}

auto Holds(const Condition& condition, const Assignment& at) -> bool {
  return ((at.holds >> static_cast<unsigned>(condition.index)) & 1U) != 0;
}

auto GuardHolds(const Constraint& constraint, const Assignment& at) -> bool {
  return !constraint.guard ||
         Holds(constraint.guard->condition, at) != constraint.guard->negated;
}

// The disables that drop the constraint where their own guards hold: those
// stated after it and naming a variable it names.
auto DisablesOf(const RandomClass& drawn, const Constraint& constraint)
    -> std::vector<const Constraint*> {
  std::vector<const Constraint*> out;
  for (const Constraint& other : drawn.constraints) {
    const auto* disabled = std::get_if<DisableSoft>(&other.body);
    if (disabled != nullptr && &constraint < &other &&
        (NamedBySoft(constraint) & Only(disabled->variable)) != 0) {
      out.push_back(&other);
    }
  }
  return out;
}

auto IsAskedFor(
    const RandomClass& drawn, const Constraint& constraint,
    const Assignment& at) -> bool {
  return GuardHolds(constraint, at) &&
         std::ranges::none_of(
             DisablesOf(drawn, constraint), [&](const Constraint* disable) {
               return GuardHolds(*disable, at);
             });
}

// What one item of a distribution weighs together, and which values it is of.
struct WeightedItem {
  // The range, or nothing for `default`.
  std::optional<std::pair<int, int>> range;
  int weight = 0;
};

// What the text of an item gives as its weight where `at` holds.
auto WeightAt(
    const RandomClass& drawn, const WeightedRange& item, const Assignment& at)
    -> int {
  if (!item.weighed_by) {
    return item.weight;
  }
  const auto v = static_cast<std::size_t>(*item.weighed_by);
  const int held = ValueIn(drawn, at.values, v);
  return held < 0 ? held + (1 << drawn.variables[v].width) : held;
}

// The items something can be drawn from where `at` holds: one of no weight has
// none.
auto ItemsOf(
    const RandomClass& drawn, const Distribution& weighed, const Assignment& at)
    -> std::vector<WeightedItem> {
  std::vector<WeightedItem> out;
  for (const WeightedRange& item : weighed.items) {
    const int stated = WeightAt(drawn, item, at);
    const int weight =
        item.per_value ? stated * (item.high - item.low + 1) : stated;
    if (weight != 0) {
      out.push_back(
          {.range = std::pair{item.low, item.high}, .weight = weight});
    }
  }
  if (weighed.default_weight != 0) {
    out.push_back({.range = std::nullopt, .weight = weighed.default_weight});
  }
  return out;
}

auto Covers(const WeightedItem& item, const Distribution& weighed, int value)
    -> bool {
  if (item.range) {
    return item.range->first <= value && value <= item.range->second;
  }
  return std::ranges::none_of(weighed.items, [&](const WeightedRange& named) {
    return named.low <= value && value <= named.high;
  });
}

auto Meets(
    const RandomClass& drawn, const Constraint& constraint,
    const Assignment& at) -> bool {
  if (!IsAskedFor(drawn, constraint, at)) {
    return true;
  }
  const auto value = [&](int v) {
    return ValueIn(drawn, at.values, static_cast<std::size_t>(v));
  };
  return std::visit(
      Overloaded{
          [&](const Condition& condition) { return Holds(condition, at); },
          [&](const Distribution& weighed) {
            return std::ranges::any_of(
                ItemsOf(drawn, weighed, at), [&](const WeightedItem& item) {
                  return Covers(item, weighed, value(weighed.subject));
                });
          },
          [&](const AllDifferent& alike) {
            std::set<int> seen;
            for (const int v : alike.variables) {
              seen.insert(value(v));
            }
            return seen.size() == alike.variables.size();
          },
          [](const SolvedBefore&) { return true; },
          [](const DisableSoft&) { return true; }},
      constraint.body);
}

auto Filter(const Assignments& from, auto&& kept) -> Assignments {
  Assignments out;
  std::ranges::copy_if(from, std::back_inserter(out), kept);
  return out;
}

auto FilterByHardConstraints(const RandomClass& drawn, const Assignments& every)
    -> Assignments {
  return Filter(every, [&](const Assignment& at) {
    return std::ranges::all_of(
        drawn.constraints, [&](const Constraint& constraint) {
          return constraint.soft || Meets(drawn, constraint, at);
        });
  });
}

// The answers left once each soft constraint that can still be kept is, the
// last stated first (LRM 18.5.13.1), and which constraints are in force.
struct Settled {
  Assignments answers;
  std::set<const Constraint*> in_force;
};

auto Settle(const RandomClass& drawn, Assignments answers) -> Settled {
  Settled out{.answers = std::move(answers), .in_force = {}};
  for (const Constraint& constraint : drawn.constraints | std::views::reverse) {
    if (constraint.soft) {
      Assignments left = Filter(out.answers, [&](const Assignment& at) {
        return Meets(drawn, constraint, at);
      });
      if (left.empty()) {
        continue;
      }
      out.answers = std::move(left);
    }
    out.in_force.insert(&constraint);
  }
  return out;
}

// How far ahead of the last set each variable is solved: one more than the
// furthest it is ordered before.
auto RanksOf(const RandomClass& drawn) -> std::vector<int> {
  std::vector<int> ranks(drawn.variables.size(), 0);
  for (std::size_t round = 0; round < ranks.size(); ++round) {
    for (const Constraint& constraint : drawn.constraints) {
      if (const auto* order = std::get_if<SolvedBefore>(&constraint.body)) {
        int& first = ranks[static_cast<std::size_t>(order->first)];
        first =
            std::max(first, ranks[static_cast<std::size_t>(order->after)] + 1);
      }
    }
  }
  return ranks;
}

class ShareCounter {
 public:
  explicit ShareCounter(const RandomClass& drawn)
      : drawn_(&drawn), ranks_(RanksOf(drawn)) {
  }

  auto Count(const Assignments& every) -> std::map<std::uint32_t, double> {
    const Settled settled =
        Settle(*drawn_, FilterByHardConstraints(*drawn_, every));
    if (settled.answers.empty()) {
      return {};
    }
    std::vector<const Constraint*> weighed;
    for (const Constraint& constraint : drawn_->constraints) {
      if (std::holds_alternative<Distribution>(constraint.body) &&
          settled.in_force.contains(&constraint)) {
        weighed.push_back(&constraint);
      }
    }
    Draw(
        {.left = settled.answers,
         .rank = std::ranges::max(ranks_),
         .weighed = std::move(weighed),
         .last = nullptr,
         .share = 1.0});
    return std::move(shares_);
  }

 private:
  // A draw part way: what it can still become, the set being drawn, and the
  // distributions not used yet, which are looked at in turn, `last` the one
  // used last since the first of them was looked at.
  struct PartialDraw {
    Assignments left;
    int rank = 0;
    std::vector<const Constraint*> weighed;
    const Constraint* last = nullptr;
    double share = 1.0;
  };

  // What a distribution weighs by where an assignment holds: the weight of
  // each of its items, or nothing where it is not asked for.
  using Weights = std::optional<std::vector<int>>;

  [[nodiscard]] auto WeightsAt(
      const Constraint& constraint, const Assignment& at) const -> Weights {
    if (!IsAskedFor(*drawn_, constraint, at)) {
      return std::nullopt;
    }
    std::vector<int> weights;
    for (const WeightedRange& item :
         std::get<Distribution>(constraint.body).items) {
      weights.push_back(WeightAt(*drawn_, item, at));
    }
    return weights;
  }

  // Whether what the distribution weighs by is the same whatever is drawn.
  [[nodiscard]] auto IsKnown(
      const Constraint& constraint, const Assignments& left) const -> bool {
    const Weights first = WeightsAt(constraint, left.front());
    return std::ranges::all_of(left, [&](const Assignment& at) {
      return WeightsAt(constraint, at) == first;
    });
  }

  static auto SubjectOf(const Constraint& constraint) -> int {
    return std::get<Distribution>(constraint.body).subject;
  }
  // The variables that say whether a distribution is asked for and what its
  // items weigh.
  [[nodiscard]] auto ReadToWeigh(const Constraint& constraint) const
      -> VariableSet {
    const auto read_by_guard = [](const Constraint& of) {
      return of.guard ? of.guard->condition.reads : 0;
    };
    VariableSet reads = read_by_guard(constraint);
    for (const Constraint* disable : DisablesOf(*drawn_, constraint)) {
      reads |= read_by_guard(*disable);
    }
    for (const WeightedRange& item :
         std::get<Distribution>(constraint.body).items) {
      reads |= item.weighed_by ? Only(*item.weighed_by) : 0;
    }
    return reads;
  }

  // The assignments of `left` by the values they give `which`.
  [[nodiscard]] auto GroupBy(VariableSet which, const Assignments& left) const
      -> std::map<std::vector<int>, Assignments> {
    std::map<std::vector<int>, Assignments> out;
    for (const Assignment& at : left) {
      std::vector<int> values;
      for (std::size_t v = 0; v < ranks_.size(); ++v) {
        if (Contains(which, v)) {
          values.push_back(ValueIn(*drawn_, at.values, v));
        }
      }
      out[std::move(values)].push_back(at);
    }
    return out;
  }

  [[nodiscard]] auto VariablesOfRank(int rank) const -> VariableSet {
    VariableSet out = 0;
    for (std::size_t v = 0; v < ranks_.size(); ++v) {
      if (ranks_[v] == rank) {
        out |= VariableSet{1} << v;
      }
    }
    return out;
  }

  void Draw(PartialDraw at) {
    if (at.rank < 0) {
      shares_[at.left.front().values] += at.share;
      return;
    }
    std::vector<const Constraint*> due;
    std::ranges::copy_if(
        at.weighed, std::back_inserter(due), [&](const Constraint* one) {
          return ranks_[static_cast<std::size_t>(SubjectOf(*one))] >= at.rank;
        });
    const auto known = std::ranges::find_if(due, [&](const Constraint* one) {
      return (at.last == nullptr || at.last < one) && IsKnown(*one, at.left);
    });
    if (known != due.end()) {
      Weigh(std::move(at), **known);
      return;
    }
    if (at.last != nullptr) {
      at.last = nullptr;
      Draw(std::move(at));
      return;
    }
    if (!due.empty()) {
      DrawWeights(at, due);
      return;
    }
    const VariableSet here = VariablesOfRank(at.rank);
    const auto values = GroupBy(here, at.left);
    for (const auto& [value, left] : values) {
      Draw(
          {.left = left,
           .rank = at.rank - 1,
           .weighed = at.weighed,
           .last = nullptr,
           .share = at.share / static_cast<double>(values.size())});
    }
  }

  // Whether the distribution is asked for and what its items weigh is one
  // answer for everything left; an item nothing left is of is out of the
  // weighing.
  void Weigh(PartialDraw at, const Constraint& constraint) {
    std::erase(at.weighed, &constraint);
    at.last = &constraint;
    if (!IsAskedFor(*drawn_, constraint, at.left.front())) {
      Draw(std::move(at));
      return;
    }
    const auto& weighed = std::get<Distribution>(constraint.body);
    std::vector<std::pair<Assignments, int>> items;
    int all = 0;
    for (const WeightedItem& item :
         ItemsOf(*drawn_, weighed, at.left.front())) {
      Assignments left = Filter(at.left, [&](const Assignment& one) {
        return Covers(
            item, weighed,
            ValueIn(
                *drawn_, one.values,
                static_cast<std::size_t>(weighed.subject)));
      });
      if (!left.empty()) {
        all += item.weight;
        items.emplace_back(std::move(left), item.weight);
      }
    }
    for (auto& [left, weight] : items) {
      Draw(
          {.left = std::move(left),
           .rank = at.rank,
           .weighed = at.weighed,
           .last = &constraint,
           .share = at.share * weight / all});
    }
  }

  // The items of the distribution, by their place, that `at` could be picked
  // by.
  [[nodiscard]] auto PickedBy(
      const Constraint& constraint, const Assignment& at) const
      -> std::vector<std::size_t> {
    const auto& weighed = std::get<Distribution>(constraint.body);
    const int value =
        ValueIn(*drawn_, at.values, static_cast<std::size_t>(weighed.subject));
    std::vector<std::size_t> out;
    bool named = false;
    for (std::size_t i = 0; i < weighed.items.size(); ++i) {
      const WeightedRange& item = weighed.items[i];
      if (item.low <= value && value <= item.high) {
        named = true;
        if (WeightAt(*drawn_, item, at) != 0) {
          out.push_back(i);
        }
      }
    }
    if (!named && weighed.default_weight != 0) {
      out.push_back(weighed.items.size());
    }
    return out;
  }

  // Whether some weights of `one` leave `other` asked for and without an item
  // it could otherwise pick.
  [[nodiscard]] auto TakesAnItem(
      const Constraint& one, const Constraint& other,
      const Assignments& left) const -> bool {
    std::set<std::size_t> all;
    std::map<Weights, std::set<std::size_t>> left_by;
    for (const Assignment& at : left) {
      if (IsAskedFor(*drawn_, other, at)) {
        const std::vector<std::size_t> items = PickedBy(other, at);
        all.insert(items.begin(), items.end());
        left_by[WeightsAt(one, at)].insert(items.begin(), items.end());
      }
    }
    return std::ranges::any_of(
        left_by, [&](const auto& each) { return each.second != all; });
  }

  // Settles the weights of the distributions that take no item from another by
  // them, or of the first alone where each takes one: each outcome is as likely
  // as a draw of the set, with the variables they read, makes it, and nothing
  // else of that draw is kept. One that comes to take an item once those before
  // it are settled is left for later.
  void DrawWeights(
      const PartialDraw& at, const std::vector<const Constraint*>& due) {
    const auto takes_none = [&](const Constraint* one,
                                const Assignments& left) {
      return std::ranges::none_of(due, [&](const Constraint* other) {
        return other != one && TakesAnItem(*one, *other, left);
      });
    };
    std::vector<const Constraint*> first;
    std::ranges::copy_if(
        due, std::back_inserter(first),
        [&](const Constraint* one) { return takes_none(one, at.left); });
    if (first.empty()) {
      first.push_back(due.front());
    }
    VariableSet drawn = VariablesOfRank(at.rank);
    for (const Constraint* one : first) {
      drawn |= ReadToWeigh(*one);
    }
    std::vector<Assignments> outcomes{at.left};
    for (const Constraint* one : first) {
      std::vector<Assignments> parted;
      for (Assignments& left : outcomes) {
        if (one != first.front() && !takes_none(one, left)) {
          parted.push_back(std::move(left));
          continue;
        }
        std::map<Weights, Assignments> by_weights;
        for (const Assignment& each : left) {
          by_weights[WeightsAt(*one, each)].push_back(each);
        }
        for (auto& [weights, with] : by_weights) {
          parted.push_back(std::move(with));
        }
      }
      outcomes = std::move(parted);
    }
    // A value drawn settles every weight held, so it is of one outcome alone.
    const auto draws = static_cast<double>(GroupBy(drawn, at.left).size());
    for (Assignments& left : outcomes) {
      const auto drawn_with = static_cast<double>(GroupBy(drawn, left).size());
      Draw(
          {.left = std::move(left),
           .rank = at.rank,
           .weighed = at.weighed,
           .last = nullptr,
           .share = at.share * drawn_with / draws});
    }
  }

  const RandomClass* drawn_;
  std::vector<int> ranks_;
  std::map<std::uint32_t, double> shares_;
};

// Whether counts this far from their shares come up less than about once in
// ten million. Answers due too seldom for the test to say anything of them are
// held together as one.
auto RejectsShares(
    const std::map<std::uint32_t, double>& shares,
    const std::vector<std::optional<std::uint32_t>>& calls) -> bool {
  constexpr double kFewestExpected = 8;
  constexpr double kUnlikely = 5.3;
  std::map<std::uint32_t, double> seen;
  for (const std::optional<std::uint32_t>& call : calls) {
    seen[*call] += 1;
  }
  std::vector<Cell> cells;
  Cell seldom;
  for (const auto& [values, share] : shares) {
    const double expected = share * static_cast<double>(calls.size());
    if (expected >= kFewestExpected) {
      cells.push_back({.expected = expected, .seen = seen[values]});
    } else {
      seldom.expected += expected;
      seldom.seen += seen[values];
    }
  }
  if (seldom.expected >= kFewestExpected) {
    cells.push_back(seldom);
  } else if (
      seldom.seen >
      seldom.expected + (8 * std::sqrt(seldom.expected + 1)) + 4) {
    return true;
  }
  return cells.size() > 1 && ChiSquaredDeviate(cells) > kUnlikely;
}

auto ChoosesPartFirst(const RandomClass& drawn) -> bool {
  return drawn.array.has_value() ||
         std::ranges::any_of(drawn.variables, &RandomVariable::cyclic) ||
         std::ranges::any_of(
             drawn.constraints, [](const Constraint& constraint) {
               const auto* body = std::get_if<Condition>(&constraint.body);
               return body != nullptr && body->calls;
             });
}

// Every assignment that keeps the soft constraints that can be kept once a
// cyclic variable, chosen before any of them is asked, holds what it holds.
auto LegalAssignments(const RandomClass& drawn, const Assignments& met)
    -> std::set<std::uint32_t> {
  std::map<std::vector<int>, Assignments> by_cyclic;
  for (const Assignment& at : met) {
    std::vector<int> chosen;
    for (std::size_t v = 0; v < drawn.variables.size(); ++v) {
      if (drawn.variables[v].cyclic) {
        chosen.push_back(ValueIn(drawn, at.values, v));
      }
    }
    by_cyclic[std::move(chosen)].push_back(at);
  }
  std::set<std::uint32_t> out;
  for (auto& [chosen, answers] : by_cyclic) {
    for (const Assignment& at : Settle(drawn, std::move(answers)).answers) {
      out.insert(at.values);
    }
  }
  return out;
}

}  // namespace

auto NameOf(Disagreement disagreement) -> std::string_view {
  switch (disagreement) {
    case Disagreement::kDrewWithoutAnswer:
      return "drew though nothing meets every hard constraint";
    case Disagreement::kFailedWithAnswer:
      return "failed though something meets every hard constraint";
    case Disagreement::kBrokeHardConstraint:
      return "drew what breaks a hard constraint";
    case Disagreement::kDroppedSoftConstraint:
      return "drew what drops a soft constraint that could be kept";
    case Disagreement::kWrongShares:
      return "drew some answers too often and others too seldom";
  }
  std::unreachable();
}

auto SharesOf(const RandomClass& drawn, const std::vector<Assignment>& every)
    -> std::map<std::uint32_t, double> {
  return ShareCounter(drawn).Count(every);
}

auto DisagreementOf(
    const RandomClass& drawn, const std::vector<Assignment>& every,
    const std::vector<std::optional<std::uint32_t>>& calls)
    -> std::optional<Disagreement> {
  const Assignments met = FilterByHardConstraints(drawn, every);
  const auto failed = std::ranges::count_if(
      calls, [](const std::optional<std::uint32_t>& call) { return !call; });
  if (met.empty()) {
    if (failed == std::ssize(calls)) {
      return std::nullopt;
    }
    return Disagreement::kDrewWithoutAnswer;
  }
  const bool part_first = ChoosesPartFirst(drawn);
  if (failed == std::ssize(calls) || (failed != 0 && !part_first)) {
    return Disagreement::kFailedWithAnswer;
  }
  std::set<std::uint32_t> hard;
  for (const Assignment& at : met) {
    hard.insert(at.values);
  }
  const std::set<std::uint32_t> kept = LegalAssignments(drawn, met);
  const auto drew_outside = [&](const std::set<std::uint32_t>& allowed) {
    return std::ranges::any_of(
        calls, [&](const std::optional<std::uint32_t>& call) {
          return call && !allowed.contains(*call);
        });
  };
  if (drew_outside(hard)) {
    return Disagreement::kBrokeHardConstraint;
  }
  if (drew_outside(kept)) {
    return Disagreement::kDroppedSoftConstraint;
  }
  if (!part_first && RejectsShares(SharesOf(drawn, every), calls)) {
    return Disagreement::kWrongShares;
  }
  return std::nullopt;
}

}  // namespace lyra::test

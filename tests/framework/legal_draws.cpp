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

auto IsAskedFor(const Constraint& constraint, const Assignment& at) -> bool {
  return !constraint.guard ||
         Holds(constraint.guard->condition, at) != constraint.guard->negated;
}

// What one item of a distribution weighs together, and which values it is of.
struct WeightedItem {
  // The range, or nothing for `default`.
  std::optional<std::pair<int, int>> range;
  int weight = 0;
};

// The items something can be drawn from: one of no weight has none.
auto ItemsOf(const Distribution& weighed) -> std::vector<WeightedItem> {
  std::vector<WeightedItem> out;
  for (const WeightedRange& item : weighed.items) {
    const int weight =
        item.per_value ? item.weight * (item.high - item.low + 1) : item.weight;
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
  if (!IsAskedFor(constraint, at)) {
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
                ItemsOf(weighed), [&](const WeightedItem& item) {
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
          [](const SolvedBefore&) { return true; }},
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
         .drawn = 0,
         .share = 1.0});
    return std::move(shares_);
  }

 private:
  // A draw part way: what it can still become, the set being drawn, the
  // distributions not used yet, and the variables drawn already.
  struct PartialDraw {
    Assignments left;
    int rank = 0;
    std::vector<const Constraint*> weighed;
    VariableSet drawn = 0;
    double share = 1.0;
  };

  static auto SubjectOf(const Constraint& constraint) -> int {
    return std::get<Distribution>(constraint.body).subject;
  }
  static auto GuardReads(const Constraint& constraint) -> VariableSet {
    return constraint.guard ? constraint.guard->condition.reads : 0;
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
    const auto ready = std::ranges::find_if(due, [&](const Constraint* one) {
      return (GuardReads(*one) & ~at.drawn) == 0;
    });
    if (ready != due.end()) {
      Weigh(std::move(at), **ready);
      return;
    }
    if (!due.empty()) {
      DrawWhatGuardsRead(std::move(at), due);
      return;
    }
    const VariableSet here = VariablesOfRank(at.rank);
    const auto values = GroupBy(here, at.left);
    for (const auto& [value, left] : values) {
      Draw(
          {.left = left,
           .rank = at.rank - 1,
           .weighed = at.weighed,
           .drawn = at.drawn | here,
           .share = at.share / static_cast<double>(values.size())});
    }
  }

  // Every guard is drawn, so whether the distribution is asked for is one
  // answer for everything left; an item nothing left is of is out of the
  // weighing.
  void Weigh(PartialDraw at, const Constraint& constraint) {
    std::erase(at.weighed, &constraint);
    if (!IsAskedFor(constraint, at.left.front())) {
      Draw(std::move(at));
      return;
    }
    const auto& weighed = std::get<Distribution>(constraint.body);
    std::vector<std::pair<Assignments, int>> items;
    int all = 0;
    for (const WeightedItem& item : ItemsOf(weighed)) {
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
           .drawn = at.drawn,
           .share = at.share * weight / all});
    }
  }

  // Draws what guards read, first the guards that read no other
  // distribution's subject. Those variables are drawn as they would be with
  // the rest of the set.
  void DrawWhatGuardsRead(
      const PartialDraw& at, const std::vector<const Constraint*>& due) {
    VariableSet subjects = 0;
    for (const Constraint* one : due) {
      subjects |= Only(SubjectOf(*one));
    }
    VariableSet free = 0;
    VariableSet all = 0;
    for (const Constraint* one : due) {
      const VariableSet reads = GuardReads(*one) & ~at.drawn;
      all |= reads;
      if ((reads & subjects & ~Only(SubjectOf(*one))) == 0) {
        free |= reads;
      }
    }
    const VariableSet read = free != 0 ? free : all;
    const auto whole = GroupBy(VariablesOfRank(at.rank) | read, at.left);
    std::map<std::vector<int>, double> chance;
    for (const auto& [values, left] : whole) {
      chance[GroupBy(read, left).begin()->first] +=
          1.0 / static_cast<double>(whole.size());
    }
    for (auto& [values, left] : GroupBy(read, at.left)) {
      Draw(
          {.left = left,
           .rank = at.rank,
           .weighed = at.weighed,
           .drawn = at.drawn | read,
           .share = at.share * chance.at(values)});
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

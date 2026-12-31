#include "lyra/runtime/distinct_values.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"

namespace lyra::runtime {

namespace {

// Numbers in a row that are in the same sets, how many of them can be of use,
// and the values that have one of them each.
struct AlikeNumbers {
  std::size_t count = 0;
  std::vector<std::size_t> held_by;
};

// The domains of the values that may find no number left. One of at least as
// many numbers as there are values always finds one after the others have
// theirs, so it is left out, and the rest is asked the same again.
auto ShortDomains(std::span<const ValueSet> domains)
    -> std::vector<const ValueSet*> {
  std::vector<std::pair<std::uint64_t, const ValueSet*>> by_count;
  for (const ValueSet& domain : domains) {
    by_count.emplace_back(domain.CountUpTo(domains.size()), &domain);
  }
  std::ranges::stable_sort(
      by_count, {}, [](const auto& of) { return of.first; });
  while (!by_count.empty() && by_count.back().first >= by_count.size()) {
    by_count.pop_back();
  }
  std::vector<const ValueSet*> out;
  out.reserve(by_count.size());
  for (const auto& [count, domain] : by_count) {
    out.push_back(domain);
  }
  return out;
}

}  // namespace

auto CanAllDiffer(std::span<const ValueSet> domains) -> bool {
  const std::vector<const ValueSet*> values = ShortDomains(domains);

  // Where a range begins, and one past where one ends.
  std::vector<std::uint64_t> edges;
  for (const ValueSet* domain : values) {
    for (const ValueRange& range : domain->Ranges()) {
      edges.push_back(range.low);
      edges.push_back(range.high + 1);
    }
  }
  std::ranges::sort(edges);
  const auto repeated = std::ranges::unique(edges);
  edges.erase(repeated.begin(), repeated.end());

  // The numbers from each edge up to the next. A range that holds the greatest
  // number of a word ends at an edge of zero, which its numbers never reach.
  std::vector<AlikeNumbers> numbers(edges.size());
  std::vector<std::vector<std::size_t>> may_have(values.size());
  for (std::size_t value = 0; value < values.size(); ++value) {
    for (const ValueRange& range : values[value]->Ranges()) {
      auto at = static_cast<std::size_t>(
          std::ranges::lower_bound(edges, range.low) - edges.begin());
      for (; at < edges.size() && edges[at] <= range.high; ++at) {
        const std::uint64_t last = at + 1 < edges.size()
                                       ? std::min(range.high, edges[at + 1] - 1)
                                       : range.high;
        numbers[at].count = static_cast<std::size_t>(std::min<std::uint64_t>(
                                last - edges[at], values.size() - 1)) +
                            1;
        may_have[value].push_back(at);
      }
    }
  }

  // Finds a number for `value`, one that has it taking another where there is
  // one for it (an augmenting path), past the numbers `tried`.
  std::vector<bool> tried;
  const std::function<bool(std::size_t)> place = [&](std::size_t value) {
    for (const std::size_t at : may_have[value]) {
      if (tried[at]) {
        continue;
      }
      tried[at] = true;
      std::vector<std::size_t>& held_by = numbers[at].held_by;
      if (held_by.size() < numbers[at].count) {
        held_by.push_back(value);
        return true;
      }
      for (std::size_t& holder : held_by) {
        if (place(holder)) {
          holder = value;
          return true;
        }
      }
    }
    return false;
  };
  for (std::size_t value = 0; value < values.size(); ++value) {
    tried.assign(numbers.size(), false);
    if (!place(value)) {
      return false;
    }
  }
  return true;
}

auto DifferingValuesOf(TermFacts& facts, const Component& component)
    -> DifferingValues {
  const std::size_t count = component.leaves.size();
  DifferingValues out;
  // By value, the sets it is in, and the values a relation of two says it
  // differs from.
  std::vector<std::vector<std::size_t>> sets_of(count);
  std::vector<std::vector<bool>> differs(count);
  struct OfTwo {
    std::size_t relation = 0;
    std::size_t a = 0;
    std::size_t b = 0;
  };
  std::vector<OfTwo> of_two;
  out.only_differ.assign(component.relations.size(), false);
  for (std::size_t i = 0; i < component.relations.size(); ++i) {
    const TermId relation = component.relations[i];
    if (const auto* leaves = facts.OnlySaysAllDiffer(relation)) {
      out.only_differ[i] = true;
      std::vector<std::size_t>& set = out.sets.emplace_back();
      for (const LeafId leaf : *leaves) {
        set.push_back(component.PlaceOf(leaf));
        sets_of[set.back()].push_back(out.sets.size() - 1);
      }
    } else if (facts.OnlySaysTwoDiffer(relation)) {
      const ComparedPair& pair = facts.ShapeOf(relation).pairs.front();
      const std::size_t a = component.PlaceOf(pair.a);
      const std::size_t b = component.PlaceOf(pair.b);
      differs[a].resize(count, false);
      differs[b].resize(count, false);
      differs[a][b] = true;
      differs[b][a] = true;
      of_two.push_back({.relation = i, .a = a, .b = b});
    }
  }

  // Two that have no number in common differ whatever is said of them.
  const auto apart = [&](std::size_t a, std::size_t b) {
    return differs[a][b] ||
           (component.domains[a] & component.domains[b]).Empty();
  };
  const auto may_join = [&](std::size_t value) {
    return sets_of[value].empty() && !differs[value].empty();
  };
  for (std::size_t first = 0; first < count; ++first) {
    if (!may_join(first)) {
      continue;
    }
    std::vector<std::size_t> set{first};
    for (std::size_t next = first + 1; next < count; ++next) {
      if (may_join(next) && std::ranges::all_of(set, [&](std::size_t of) {
            return apart(of, next);
          })) {
        set.push_back(next);
      }
    }
    if (set.size() > 2) {
      for (const std::size_t value : set) {
        sets_of[value].push_back(out.sets.size());
      }
      out.sets.push_back(std::move(set));
    }
  }
  for (const auto& [relation, a, b] : of_two) {
    out.only_differ[relation] =
        std::ranges::find_first_of(sets_of[a], sets_of[b]) != sets_of[a].end();
  }
  return out;
}

}  // namespace lyra::runtime

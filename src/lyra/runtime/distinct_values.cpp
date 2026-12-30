#include "lyra/runtime/distinct_values.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <span>
#include <utility>
#include <vector>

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

}  // namespace lyra::runtime

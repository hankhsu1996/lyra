#include "lyra/runtime/sums_and_distances.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/distinct_values.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/linear_relation.hpp"
#include "lyra/runtime/term_facts.hpp"

namespace lyra::runtime {

SumsAndDistances::SumsAndDistances(
    const ConstraintTerms& terms, TermFacts& facts, const Component& component)
    : terms_(&terms),
      component_(&component),
      differing_(DifferingValuesOf(facts, component)),
      is_signed_(component.leaves.size()) {
  // With no more values than this, each of a word and counted no more often
  // than is taken here, no sum passes what an integer holds.
  constexpr std::size_t kMostValues = std::size_t{1} << 12U;
  const std::vector<TermId>& relations = component.relations;
  bool has_sum = false;
  for (std::size_t i = 0; i < relations.size(); ++i) {
    has_sum = has_sum || (!differing_.only_differ[i] &&
                          facts.ShapeOf(relations[i]).leaves.size() > 2);
  }
  if (!has_sum || component.leaves.size() > kMostValues) {
    return;
  }
  for (std::size_t i = 0; i < relations.size(); ++i) {
    if (differing_.only_differ[i]) {
      continue;
    }
    const auto linear = LinearRelationOf(terms, facts, component, relations[i]);
    if (linear.has_value() && ReadsAlike(*linear)) {
      Take(i, *linear);
    }
  }
}

auto SumsAndDistances::IntegersAt(std::size_t place) const
    -> std::vector<IntegerRange> {
  return IntegersOf(component_->domains[place], WidthAt(place), IsSigned(place))
      .integers;
}

auto SumsAndDistances::WidthAt(std::size_t place) const -> std::uint32_t {
  return terms_->WidthOf(terms_->TermOf(component_->leaves[place]));
}

auto SumsAndDistances::ReadsAlike(const LinearRelation& relation) -> bool {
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

void SumsAndDistances::Take(std::size_t at, const LinearRelation& relation) {
  // The most a sum may count a value, for as many values as are taken here.
  constexpr Integer kMostTimes = Integer{1} << 32U;
  const auto& [addends, sums] = relation;
  if (addends.size() > 2) {
    std::vector<Integer> coefficients(component_->leaves.size(), 0);
    for (const Addend& addend : addends) {
      if (addend.coefficient > kMostTimes || addend.coefficient < -kMostTimes) {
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
  Distance& distance =
      distances_
          .try_emplace(
              {from, to}, Distance{.apart = sums.front(), .relations = {}})
          .first->second;
  distance.apart = {
      .low = std::max(distance.apart.low, sums.front().low),
      .high = std::min(distance.apart.high, sums.front().high)};
  distance.relations.push_back(at);
}

}  // namespace lyra::runtime

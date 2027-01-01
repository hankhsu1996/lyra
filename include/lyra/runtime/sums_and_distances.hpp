#pragma once

#include <cstddef>
#include <cstdint>
#include <map>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/distinct_values.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/linear_relation.hpp"
#include "lyra/runtime/term_facts.hpp"

namespace lyra::runtime {

// What the relations of a component say of sums of its values, each named by
// its place: what sums of more than two may be, how far one of two lies past
// the other, and which all differ.
class SumsAndDistances {
 public:
  // How far one value lies past another.
  struct Distance {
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

  // Of `component`, which outlives this. Nothing but what differs is read where
  // no relation is of more than two values, or where a sum over them might pass
  // what an integer holds.
  SumsAndDistances(
      const ConstraintTerms& terms, TermFacts& facts,
      const Component& component);

  [[nodiscard]] auto Differing() const -> const DifferingValues& {
    return differing_;
  }
  [[nodiscard]] auto Sums() const -> const std::vector<Sum>& {
    return sums_;
  }
  // By the places of the value it is from and the one it is to.
  [[nodiscard]] auto Distances() const
      -> const std::map<std::pair<std::size_t, std::size_t>, Distance>& {
    return distances_;
  }
  // Whether the sums and distances read the value as two's complement.
  [[nodiscard]] auto IsSigned(std::size_t place) const -> bool {
    return is_signed_[place].value_or(false);
  }
  // The numbers the value may be, as they are read.
  [[nodiscard]] auto IntegersAt(std::size_t place) const
      -> std::vector<IntegerRange>;
  [[nodiscard]] auto WidthAt(std::size_t place) const -> std::uint32_t;

 private:
  // Whether `relation` adds each value as the integer those before it do.
  auto ReadsAlike(const LinearRelation& relation) -> bool;
  void Take(std::size_t at, const LinearRelation& relation);

  const ConstraintTerms* terms_;
  const Component* component_;
  DifferingValues differing_;
  // By value, how the relations taken add it; none where none does.
  std::vector<std::optional<bool>> is_signed_;
  std::map<std::pair<std::size_t, std::size_t>, Distance> distances_;
  std::vector<Sum> sums_;
};

}  // namespace lyra::runtime

#pragma once

#include <cstddef>
#include <span>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"

namespace lyra::runtime {

// Whether values that must all differ can each be a number of its own, each one
// a number of its set in `domains`. It is a matching of the values to the
// numbers (as a constraint solver decides that variables all differ; Regin,
// AAAI 1994), numbers in the same of the sets standing as one, so it costs by
// the ranges and not by how many numbers they hold.
[[nodiscard]] auto CanAllDiffer(std::span<const ValueSet> domains) -> bool;

// What the relations of a component say of values that differ.
struct DifferingValues {
  // Values all of which differ, three or more, by their places in increasing
  // order. Each relation that says it of several values gives a set, and such
  // sets may share values. The values in none of those are put in further sets
  // by the relations of two, each value in one at most.
  std::vector<std::vector<std::size_t>> sets;
  // The relations that say anything else.
  std::vector<TermId> others;
};
[[nodiscard]] auto DifferingValuesOf(
    TermFacts& facts, const Component& component) -> DifferingValues;

}  // namespace lyra::runtime

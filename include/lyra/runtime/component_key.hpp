#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"

namespace lyra::runtime {

// The values of a component whose numbers may all be renamed alike without
// changing how many solutions it has: each is only compared for equality with
// another of them, or asked whether it is one of some numbers. Named by the
// least of them.
struct Sort {
  LeafId least;

  auto operator<=>(const Sort&) const = default;
};

// The numbers the values of each sort may be, in an order that is a property of
// the component and not of the numbers: first those some relation names, one
// by one, then the others by the sets of them nothing tells apart. Where two
// components have one key, the numbers standing in one place of each are each
// other's under a renaming that takes one's solutions to the other's.
struct NumbersInOrder {
  struct Named {
    Sort sort;
    std::uint64_t number = 0;

    auto operator==(const Named&) const -> bool = default;
  };
  struct Alike {
    Sort sort;
    ValueSet numbers;

    auto operator==(const Alike&) const -> bool = default;
  };

  std::vector<Named> named;
  std::vector<Alike> alike;

  auto operator==(const NumbersInOrder&) const -> bool = default;

  // The number of the values of `sort` that stands in `to` where `number`
  // stands here.
  [[nodiscard]] auto Renamed(
      Sort sort, std::uint64_t number, const NumbersInOrder& to) const
      -> std::uint64_t;
  [[nodiscard]] auto HeldBytes() const -> std::size_t;
};

// Runs of named numbers of one length, one after another in the order, any two
// of which may change places, each number with the one as far into its run,
// without changing which assignments are solutions: relations name the numbers
// of a run together, and what they ask of one run they ask of the other.
struct LikeRuns {
  std::size_t first = 0;
  std::size_t length = 0;
  std::size_t count = 0;
};

// A component as anything counting its solutions sees it, whatever numbers its
// sorts are named by.
struct ComponentKey {
  std::vector<std::uint64_t> words;
  // By the places of the component's values.
  std::vector<std::optional<Sort>> sort_of;
  NumbersInOrder numbers;
  // Every named number is in one of these.
  std::vector<LikeRuns> runs;
};

struct ComponentKeyHash {
  auto operator()(const std::vector<std::uint64_t>& words) const
      -> std::size_t {
    std::size_t seed = words.size();
    for (const std::uint64_t word : words) {
      base::HashCombine(seed, word);
    }
    return seed;
  }
};

// The key of `component`, of whose values `asked` tells, by their places, which
// are counted. Two components over the values of one problem have equal keys
// only where renaming numbers makes one the other; that a renaming would, the
// keys need not show, since no search is made for one (component caching up to
// symmetry; van Bremen, Derkinderen, Sharma, Roy and Meel, AAAI 2021).
[[nodiscard]] auto KeyOf(
    TermFacts& facts, const Component& component,
    const std::vector<bool>& asked) -> ComponentKey;

}  // namespace lyra::runtime

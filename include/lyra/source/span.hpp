#pragma once

#include <compare>
#include <cstddef>
#include <cstdint>

#include "lyra/base/hash.hpp"

namespace lyra::source {

// A piece of the source, as the front end named it: where it starts and where
// it ends, each a value of the front end's own. Whoever holds one hands it
// back; only what stands for the front end reads one, which is what lets a
// piece of text that came out of a macro still be told apart from the macro's
// use when it is shown. Zero at both ends is no piece.
struct Span {
  std::uint64_t start = 0;
  std::uint64_t end = 0;

  auto operator<=>(const Span&) const -> std::strong_ordering = default;

  struct Hash {
    auto operator()(const Span& span) const -> std::size_t {
      std::size_t seed = span.start;
      base::HashCombine(seed, span.end);
      return seed;
    }
  };
};

}  // namespace lyra::source

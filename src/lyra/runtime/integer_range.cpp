#include "lyra/runtime/integer_range.hpp"

#include <algorithm>
#include <array>
#include <cstdint>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

auto NaturalOf(Integer number) -> Natural {
  constexpr std::uint32_t kWordBits = 64;
  const std::array<std::uint64_t, 2> words{
      static_cast<std::uint64_t>(number),
      static_cast<std::uint64_t>(number >> kWordBits)};
  return Natural::FromWords(words);
}

auto IntegerBelow(DrawRng& rng, Integer bound) -> Integer {
  Integer number = 0;
  std::uint32_t shift = 0;
  const Natural drawn = Natural::DrawBelow(rng, NaturalOf(bound));
  for (const std::uint64_t word : drawn.Words()) {
    number += Integer{word} << shift;
    shift += 64;
  }
  return number;
}

auto MergedRanges(std::vector<IntegerRange> ranges)
    -> std::vector<IntegerRange> {
  std::ranges::sort(ranges, {}, &IntegerRange::low);
  std::vector<IntegerRange> out;
  for (const IntegerRange& range : ranges) {
    if (!out.empty() && range.low <= out.back().high + 1) {
      out.back().high = std::max(out.back().high, range.high);
    } else {
      out.push_back(range);
    }
  }
  return out;
}

auto QuotientsOf(std::span<const IntegerRange> sums, Integer added, Integer by)
    -> std::vector<IntegerRange> {
  std::vector<IntegerRange> out;
  for (const IntegerRange& sum : sums) {
    const IntegerRange divided =
        DividedBy({.low = sum.low - added, .high = sum.high - added}, by);
    if (divided.low <= divided.high) {
      out.push_back(divided);
    }
  }
  return MergedRanges(std::move(out));
}

auto Intersection(
    const std::vector<IntegerRange>& a, const std::vector<IntegerRange>& b)
    -> std::vector<IntegerRange> {
  std::vector<IntegerRange> out;
  auto of_a = a.begin();
  auto of_b = b.begin();
  while (of_a != a.end() && of_b != b.end()) {
    const Integer low = std::max(of_a->low, of_b->low);
    const Integer high = std::min(of_a->high, of_b->high);
    if (low <= high) {
      out.push_back({.low = low, .high = high});
    }
    if (of_a->high < of_b->high) {
      ++of_a;
    } else {
      ++of_b;
    }
  }
  return out;
}

auto Without(std::span<const IntegerRange> ranges, const IntegerRange& within)
    -> std::vector<IntegerRange> {
  std::vector<IntegerRange> out;
  Integer from = within.low;
  for (const auto& [low, high] : ranges) {
    if (from < low) {
      out.push_back({.low = from, .high = low - 1});
    }
    from = high + 1;
  }
  if (from <= within.high) {
    out.push_back({.low = from, .high = within.high});
  }
  return out;
}

}  // namespace lyra::runtime

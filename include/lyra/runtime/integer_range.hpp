#pragma once

#include <cstddef>
#include <span>
#include <vector>

namespace lyra::runtime {

// A number of a sum over values, below zero too. Whoever makes one sees to it
// that it stays far enough inside what this holds for a few to be added.
using Integer = __int128;

// Every integer from `low` up to `high`, both among them.
struct IntegerRange {
  Integer low = 0;
  Integer high = 0;

  auto operator==(const IntegerRange&) const -> bool = default;
};

// The most ranges the numbers a sum may be are kept as.
constexpr std::size_t kMostRanges = 1024;

// `a` divided by `b`, which is above zero, rounded down and rounded up.
[[nodiscard]] constexpr auto FloorOf(Integer a, Integer b) -> Integer {
  return (a / b) - (a % b < 0 ? 1 : 0);
}
[[nodiscard]] constexpr auto CeilingOf(Integer a, Integer b) -> Integer {
  return (a / b) + (a % b > 0 ? 1 : 0);
}

// From the least to the greatest of the integers of `range`, each times `by`.
[[nodiscard]] constexpr auto Times(const IntegerRange& range, Integer by)
    -> IntegerRange {
  return by < 0 ? IntegerRange{.low = range.high * by, .high = range.low * by}
                : IntegerRange{.low = range.low * by, .high = range.high * by};
}
// The integers that times `by`, which is not zero, lie in `range`; none where
// its least is past its greatest.
[[nodiscard]] constexpr auto DividedBy(const IntegerRange& range, Integer by)
    -> IntegerRange {
  const auto [low, high] = by < 0 ? Times(range, -1) : range;
  const Integer size = by < 0 ? -by : by;
  return {.low = CeilingOf(low, size), .high = FloorOf(high, size)};
}

// The integers of `ranges`, in whatever order and however they overlap, as
// ranges in increasing order no two of which overlap or touch.
[[nodiscard]] auto MergedRanges(std::vector<IntegerRange> ranges)
    -> std::vector<IntegerRange>;

// The integers that times `by`, which is not zero, are in some range of `sums`
// less `added`.
[[nodiscard]] auto QuotientsOf(
    std::span<const IntegerRange> sums, Integer added, Integer by)
    -> std::vector<IntegerRange>;

// The integers in some range of `a` and in some of `b`, each in increasing
// order.
[[nodiscard]] auto Intersection(
    const std::vector<IntegerRange>& a, const std::vector<IntegerRange>& b)
    -> std::vector<IntegerRange>;

// The integers of `within` in none of `ranges`, which are in increasing order
// and lie in it.
[[nodiscard]] auto Without(
    std::span<const IntegerRange> ranges, const IntegerRange& within)
    -> std::vector<IntegerRange>;

}  // namespace lyra::runtime

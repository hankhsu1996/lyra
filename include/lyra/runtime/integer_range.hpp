#pragma once

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

// A number of a sum over values, below zero too. Whoever makes one sees to it
// that it stays far enough inside what this holds for a few to be added.
using Integer = __int128;

// The same number, which is not below zero, as one of any size.
[[nodiscard]] auto NaturalOf(Integer number) -> Natural;
// A number from zero up to below `bound`, each as likely as any other.
[[nodiscard]] auto IntegerBelow(DrawRng& rng, Integer bound) -> Integer;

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

// The greatest number that divides both, by Euclid's algorithm: the size of the
// other where one is zero.
[[nodiscard]] constexpr auto CommonDivisor(Integer a, Integer b) -> Integer {
  while (b != 0) {
    a = std::exchange(b, a % b);
  }
  return a < 0 ? -a : a;
}

// The most that divides what each of the numbers of `ranges` lies past the
// least: zero where that is the only one.
[[nodiscard]] constexpr auto StrideOf(std::span<const IntegerRange> ranges)
    -> Integer {
  Integer stride = 0;
  for (const IntegerRange& range : ranges) {
    if (range.low != range.high) {
      return 1;
    }
    stride = CommonDivisor(stride, range.low - ranges.front().low);
  }
  return stride;
}

// From the least to the greatest of `ranges`, which are in increasing order and
// not none.
[[nodiscard]] constexpr auto Bounds(std::span<const IntegerRange> ranges)
    -> IntegerRange {
  return {.low = ranges.front().low, .high = ranges.back().high};
}
// Whether unlike integers are unlike numbers of `width` bits wherever each lies
// in one of `bounds`: all of those then read the bits as unsigned, or all as
// two's complement, an integer both read alike being either.
[[nodiscard]] constexpr auto AreReadAlike(
    std::span<const IntegerRange> bounds, std::uint32_t width) -> bool {
  const Integer half = Integer{1} << (width - 1);
  return std::ranges::all_of(
             bounds, [](const IntegerRange& of) { return of.low >= 0; }) ||
         std::ranges::all_of(
             bounds, [&](const IntegerRange& of) { return of.high < half; });
}
// Whether `number` is in one of `ranges`, which are in increasing order.
[[nodiscard]] constexpr auto Holds(
    std::span<const IntegerRange> ranges, Integer number) -> bool {
  const auto range =
      std::ranges::lower_bound(ranges, number, {}, &IntegerRange::high);
  return range != ranges.end() && range->low <= number;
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

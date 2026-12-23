#pragma once

#include <cstddef>
#include <cstdint>
#include <span>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/support/range_direction.hpp"

namespace lyra::value {

// The range of one unpacked dimension, the array's coordinate system: its left
// and right bounds and the way it runs between them, from which its low and
// high bounds and its size follow as LRM 20.7 defines them. A dimension
// holding no element is one whose right bound is a step short of its left the
// way it runs.
//
// Element order runs left-to-right (LRM 7.6), so the leftmost element (index
// `left`) is storage ordinal 0. Unlike a packed bit range, the ordinal counts
// from the left, not the least-significant end.
struct UnpackedRange {
  std::int64_t left;
  std::int64_t right;
  support::RangeDirection direction;

  // The storage ordinal of the element at a source-declared index.
  [[nodiscard]] auto ToOrdinal(std::int64_t sv) const -> std::int64_t {
    return support::IsDescending(direction) ? left - sv : sv - left;
  }
  // The lowest declared index, which is C index 0 in the DPI layout of an
  // unpacked dimension (LRM Annex H.7.3).
  [[nodiscard]] auto Low() const -> std::int64_t {
    return support::IsDescending(direction) ? right : left;
  }
  // The highest declared index, the far end of the same span. A walk in
  // ascending address runs `Low()` through here whichever way the dimension was
  // declared (LRM 21.4.3).
  [[nodiscard]] auto High() const -> std::int64_t {
    return support::IsDescending(direction) ? left : right;
  }
  [[nodiscard]] auto Count() const -> std::size_t {
    return static_cast<std::size_t>(High() - Low() + 1);
  }
};

// The range of a dimension holding no element, as an empty dynamic array's is
// (LRM 20.7).
inline constexpr UnpackedRange kEmptyRange{
    .left = 0, .right = -1, .direction = support::RangeDirection::kAscending};

// The ranges generated code states as machine integers: each dimension's left
// bound, its right and its increment, outermost dimension first.
[[nodiscard]] inline auto UnpackedRangesOf(std::span<const std::int64_t> ranges)
    -> std::vector<UnpackedRange> {
  constexpr std::size_t kIntegersPerRange = 3;
  if (ranges.size() % kIntegersPerRange != 0) {
    throw InternalError(
        "UnpackedRangesOf: a range is a left bound, a right one and an "
        "increment");
  }
  std::vector<UnpackedRange> dims;
  dims.reserve(ranges.size() / kIntegersPerRange);
  for (std::size_t i = 0; i < ranges.size(); i += kIntegersPerRange) {
    dims.push_back(
        UnpackedRange{
            .left = ranges[i],
            .right = ranges[i + 1],
            .direction = support::DirectionOfIncrement(ranges[i + 2])});
  }
  return dims;
}

// How many elements a run of dimensions spans, one where there is none; and
// where in dimension `d` the element `k` of `dims` lies, counting from its
// lowest index, the elements walked in ascending index at every dimension, the
// last fastest (LRM 21.4.3, Annex H.7.3).
[[nodiscard]] inline auto ElementsSpanned(std::span<const UnpackedRange> dims)
    -> std::size_t {
  std::size_t count = 1;
  for (const UnpackedRange& dim : dims) {
    count *= dim.Count();
  }
  return count;
}
[[nodiscard]] inline auto AscendingPositionIn(
    std::span<const UnpackedRange> dims, std::size_t d, std::size_t k)
    -> std::size_t {
  return (k / ElementsSpanned(dims.subspan(d + 1))) % dims[d].Count();
}

}  // namespace lyra::value

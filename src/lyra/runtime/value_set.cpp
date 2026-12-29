#include "lyra/runtime/value_set.hpp"

#include <algorithm>
#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <limits>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint64_t kGreatestWord =
    std::numeric_limits<std::uint64_t>::max();

// Joins each of `ranges`, in order of where they begin, to the one before it
// where it begins within that one or just past its end.
void JoinNeighbours(std::vector<ValueRange>& ranges) {
  std::size_t kept = 0;
  for (const ValueRange& range : ranges) {
    if (kept > 0 && (ranges[kept - 1].high == kGreatestWord ||
                     range.low <= ranges[kept - 1].high + 1)) {
      ranges[kept - 1].high = std::max(ranges[kept - 1].high, range.high);
    } else {
      ranges[kept++] = range;
    }
  }
  ranges.resize(kept);
}

}  // namespace

ValueSet::ValueSet(std::vector<ValueRange> ranges)
    : ranges_(std::move(ranges)) {
  std::ranges::sort(ranges_, {}, &ValueRange::low);
  JoinNeighbours(ranges_);
}

auto ValueSet::Of(ValueRange range) -> ValueSet {
  ValueSet set;
  set.ranges_.push_back(range);
  return set;
}

auto ValueSet::All(std::uint32_t width) -> ValueSet {
  return Of(ValueRange{.low = 0, .high = value::LowBits(width)});
}

auto ValueSet::Contains(std::uint64_t value) const -> bool {
  const auto after =
      std::ranges::upper_bound(ranges_, value, {}, &ValueRange::low);
  return after != ranges_.begin() && value <= std::prev(after)->high;
}

auto ValueSet::Count() const -> Natural {
  // Only every number of a whole word is more than a word counts.
  unsigned __int128 count = 0;
  for (const ValueRange& range : ranges_) {
    count += range.high - range.low;
    ++count;
  }
  const std::array words{
      static_cast<std::uint64_t>(count),
      static_cast<std::uint64_t>(count >> 64U)};
  return Natural::FromWords(words);
}

auto ValueSet::CountUpTo(std::uint64_t most) const -> std::uint64_t {
  std::uint64_t count = 0;
  for (const ValueRange& range : ranges_) {
    if (range.high - range.low >= most - count) {
      return most + 1;
    }
    count += range.high - range.low + 1;
  }
  return count;
}

auto ValueSet::CountBits() const -> std::uint32_t {
  std::uint64_t greatest_place = 0;
  for (const ValueRange& range : ranges_) {
    greatest_place += range.high - range.low + 1;
  }
  return static_cast<std::uint32_t>(std::bit_width(greatest_place - 1));
}

auto ValueSet::At(std::uint64_t place) const -> std::uint64_t {
  for (const ValueRange& range : ranges_) {
    if (place <= range.high - range.low) {
      return range.low + place;
    }
    place -= range.high - range.low + 1;
  }
  throw InternalError(
      "ValueSet: a place past the last value -- please report this as a bug");
}

auto ValueSet::Draw(DrawRng& rng) const -> std::uint64_t {
  const Natural place = Natural::DrawBelow(rng, Count());
  return At(place.IsZero() ? 0 : place.Words().front());
}

auto ValueSet::PlaceOf(std::uint64_t value) const -> std::uint64_t {
  std::uint64_t place = 0;
  for (const ValueRange& range : ranges_) {
    if (value <= range.high) {
      return value <= range.low ? place : place + (value - range.low);
    }
    place += range.high - range.low + 1;
  }
  return place;
}

auto ValueSet::Complement(std::uint32_t width) const -> ValueSet {
  const std::uint64_t greatest = value::LowBits(width);
  ValueSet out;
  std::uint64_t next = 0;
  for (const ValueRange& range : ranges_) {
    if (range.low > next) {
      out.ranges_.push_back({.low = next, .high = range.low - 1});
    }
    if (range.high >= greatest) {
      return out;
    }
    next = range.high + 1;
  }
  out.ranges_.push_back({.low = next, .high = greatest});
  return out;
}

auto ValueSet::Shifted(std::uint64_t by, std::uint32_t width) const
    -> ValueSet {
  const std::uint64_t greatest = value::LowBits(width);
  std::vector<ValueRange> moved;
  moved.reserve(ranges_.size() + 1);
  for (const ValueRange& range : ranges_) {
    const std::uint64_t low = (range.low + by) & greatest;
    const std::uint64_t high = (range.high + by) & greatest;
    if (range.high - range.low == greatest) {
      return All(width);
    }
    if (low <= high) {
      moved.push_back({.low = low, .high = high});
    } else {
      moved.push_back({.low = 0, .high = high});
      moved.push_back({.low = low, .high = greatest});
    }
  }
  return ValueSet(std::move(moved));
}

auto operator|(const ValueSet& a, const ValueSet& b) -> ValueSet {
  std::vector<ValueRange> both = a.ranges_;
  both.insert(both.end(), b.ranges_.begin(), b.ranges_.end());
  return ValueSet(std::move(both));
}

auto operator&(const ValueSet& a, const ValueSet& b) -> ValueSet {
  ValueSet out;
  auto x = a.ranges_.begin();
  auto y = b.ranges_.begin();
  while (x != a.ranges_.end() && y != b.ranges_.end()) {
    const std::uint64_t low = std::max(x->low, y->low);
    const std::uint64_t high = std::min(x->high, y->high);
    if (low <= high) {
      out.ranges_.push_back({.low = low, .high = high});
    }
    if (x->high < y->high) {
      ++x;
    } else {
      ++y;
    }
  }
  return out;
}

}  // namespace lyra::runtime

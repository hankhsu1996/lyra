#pragma once

#include <cstddef>
#include <cstdint>
#include <span>
#include <vector>

#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

// Every value from `low` up to `high`, both among them.
struct ValueRange {
  std::uint64_t low = 0;
  std::uint64_t high = 0;

  auto operator<=>(const ValueRange&) const = default;
};

// Adds `number` to `ranges`, in the last of them where it is the next number
// after it. The members of an enumeration, and lists of them, come mostly in
// such runs, so what is gathered of them stays a few ranges.
inline void AddNumber(std::vector<ValueRange>& ranges, std::uint64_t number) {
  if (!ranges.empty() && number != 0 && ranges.back().high == number - 1) {
    ranges.back().high = number;
  } else {
    ranges.push_back({.low = number, .high = number});
  }
}

// Some of the values a number of at most a word's bits can take, read as
// unsigned: ranges in increasing order, no two of which overlap or touch, so
// that equal sets are equal ranges.
class ValueSet {
 public:
  // No value.
  ValueSet() = default;
  // The values of `ranges`, in whatever order and however they overlap.
  explicit ValueSet(std::vector<ValueRange> ranges);
  [[nodiscard]] static auto Of(ValueRange range) -> ValueSet;
  [[nodiscard]] static auto Of(std::uint64_t value) -> ValueSet {
    return Of(ValueRange{.low = value, .high = value});
  }
  // Every value `width` bits hold.
  [[nodiscard]] static auto All(std::uint32_t width) -> ValueSet;

  [[nodiscard]] auto Ranges() const -> std::span<const ValueRange> {
    return ranges_;
  }
  [[nodiscard]] auto Empty() const -> bool {
    return ranges_.empty();
  }
  // Whether it is one value.
  [[nodiscard]] auto Single() const -> bool {
    return ranges_.size() == 1 && ranges_.front().low == ranges_.front().high;
  }
  // The least and the greatest of a set that is not empty.
  [[nodiscard]] auto Least() const -> std::uint64_t {
    return ranges_.front().low;
  }
  [[nodiscard]] auto Greatest() const -> std::uint64_t {
    return ranges_.back().high;
  }
  [[nodiscard]] auto Contains(std::uint64_t value) const -> bool;

  [[nodiscard]] auto Count() const -> Natural;
  // How many values there are, or one more than `most` where there are more.
  [[nodiscard]] auto CountUpTo(std::uint64_t most) const -> std::uint64_t;
  // How many bits number its values.
  [[nodiscard]] auto CountBits() const -> std::uint32_t;

  // The value `place` places after the least, of a set holding more.
  [[nodiscard]] auto At(std::uint64_t place) const -> std::uint64_t;
  // A value of a set that is not empty, each as likely as any other.
  [[nodiscard]] auto Draw(DrawRng& rng) const -> std::uint64_t;
  // How many values of the set are less than `value`.
  [[nodiscard]] auto PlaceOf(std::uint64_t value) const -> std::uint64_t;

  // The values of `width` bits that are not in it.
  [[nodiscard]] auto Complement(std::uint32_t width) const -> ValueSet;
  // Each value plus `by`, wrapping as a number of `width` bits does.
  [[nodiscard]] auto Shifted(std::uint64_t by, std::uint32_t width) const
      -> ValueSet;

  friend auto operator|(const ValueSet& a, const ValueSet& b) -> ValueSet;
  friend auto operator&(const ValueSet& a, const ValueSet& b) -> ValueSet;
  friend auto operator==(const ValueSet&, const ValueSet&) -> bool = default;
  // An order of the sets themselves, by which they are looked up.
  friend auto operator<=>(const ValueSet&, const ValueSet&) = default;

  [[nodiscard]] auto HeldBytes() const -> std::size_t {
    return ranges_.capacity() * sizeof(ValueRange);
  }

 private:
  std::vector<ValueRange> ranges_;
};

}  // namespace lyra::runtime

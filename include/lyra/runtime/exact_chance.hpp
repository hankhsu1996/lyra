#pragma once

#include <cmath>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

// A double no less than the number it is the rounded result of one operation
// for, neither below zero: a count worked out in doubles with every sum and
// product put through this is never less than the true one.
[[nodiscard]] constexpr auto RoundedUp(double nearest) -> double {
  constexpr double kMoreThanItsError = 1 + 0x1p-51;
  constexpr double kLeastWhole = 0x1p-1022;
  return (nearest * kMoreThanItsError) + kLeastWhole;
}
// The same of a whole number.
[[nodiscard]] auto RoundedUp(const Natural& number) -> double;

// A number above zero as a double of at least a half and less than one, times
// a power of two, for one that lies outside what a double reaches.
struct ScaledDouble {
  double part = 0.5;
  std::int64_t exponent = 1;

  // This times `by`, which is above zero, no less than it is.
  void MultiplyUp(double by) {
    int more = 0;
    part = std::frexp(RoundedUp(part * by), &more);
    exponent += more;
  }
  void MultiplyUp(const ScaledDouble& by) {
    exponent += by.exponent;
    MultiplyUp(by.part);
  }
};

// Of a real number whose bits below the point start with `words`, times
// `scale`, whether it is below `threshold`; none where the bits after them
// decide it.
[[nodiscard]] auto IsBelow(
    std::span<const std::uint64_t> words, double scale, double threshold)
    -> std::optional<bool>;

// Which of `count` parts a real number drawn uniformly below the last of
// `end_of` lies in, a part reaching from where the one before it ends to where
// `end_of` says that it does. Each part is drawn exactly as often as it is
// long: the real number has as many bits as it takes to tell.
template <class EndOf>
auto DrawPart(DrawRng& rng, std::size_t count, const EndOf& end_of)
    -> std::size_t {
  // Further from the end of a part than this, as a share of all of them,
  // doubles tell the side.
  constexpr double kTellsApart = 0x1p-50;
  const double all = end_of(count - 1);
  std::vector<std::uint64_t> words;
  std::uint64_t word = NextWord(rng);
  const double about = static_cast<double>(word) * 0x1p-64 * all;
  const auto first_past = [&](const auto& is_below) {
    std::size_t low = 0;
    std::size_t high = count - 1;
    while (low < high) {
      const std::size_t middle = low + ((high - low) / 2);
      const std::optional<bool> below = is_below(end_of(middle));
      if (!below.has_value()) {
        return std::optional<std::size_t>();
      }
      if (*below) {
        high = middle;
      } else {
        low = middle + 1;
      }
    }
    return std::optional(low);
  };
  const auto part = first_past([&](double end) -> std::optional<bool> {
    if (std::abs(end - about) <= all * kTellsApart) {
      return std::nullopt;
    }
    return about < end;
  });
  if (part.has_value()) {
    return *part;
  }
  while (true) {
    words.push_back(word);
    const auto exactly =
        first_past([&](double end) { return IsBelow(words, all, end); });
    if (exactly.has_value()) {
      return *exactly;
    }
    word = NextWord(rng);
  }
}

// A chance as the product and the quotient of numbers each held exactly, so
// that it comes out exactly as often as it says, whatever each was rounded
// from.
class ExactChance {
 public:
  void Times(std::uint64_t by) {
    times_.push_back(by);
    ScaleBy(static_cast<double>(by));
  }
  void Times(Natural by);
  void Times(double by) {
    times_doubles_.push_back(by);
    ScaleBy(by);
  }
  void DivideBy(std::uint64_t by) {
    over_.push_back(by);
    ScaleBy(1 / static_cast<double>(by));
  }
  // Divides by how far `low` lies below `high`.
  void DivideByDistance(double low, double high) {
    over_distances_.push_back({.low = low, .high = high});
    ScaleBy(1 / (high - low));
  }
  void MultiplyByPowerOfTwo(std::int64_t exponent) {
    power_ += exponent;
    about_.exponent += exponent;
  }

  // Whether it is above a real number whose bits below the point start with
  // `words`, without any rounding; none where the bits after them decide it. A
  // chance above one is an error of whoever made it.
  [[nodiscard]] auto IsAbove(std::span<const std::uint64_t> words) const
      -> std::optional<bool>;
  // Whether it comes out.
  [[nodiscard]] auto Happens(DrawRng& rng) const -> bool;

 private:
  struct Distance {
    double low = 0;
    double high = 0;
  };

  void ScaleBy(double by) {
    int more = 0;
    about_.part = std::frexp(about_.part * by, &more);
    about_.exponent += more;
  }
  // The same as one whole number over another.
  [[nodiscard]] auto AsFraction() const -> std::pair<Natural, Natural>;

  std::vector<std::uint64_t> times_;
  std::vector<Natural> times_naturals_;
  std::vector<double> times_doubles_;
  std::vector<std::uint64_t> over_;
  std::vector<Distance> over_distances_;
  std::int64_t power_ = 0;
  // About what it is, each operation rounded to the nearest.
  ScaledDouble about_;
};

}  // namespace lyra::runtime

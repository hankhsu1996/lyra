#include "lyra/runtime/exact_chance.hpp"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

namespace {

constexpr int kWordBits = 64;

// A whole number times a power of two, which every finite double is.
struct WholeAndPower {
  Natural whole;
  std::int64_t exponent = 0;
};
auto Exactly(double number) -> WholeAndPower {
  constexpr int kDigits = 53;
  int exponent = 0;
  const double part = std::frexp(number, &exponent);
  return {
      .whole = Natural{static_cast<std::uint64_t>(std::ldexp(part, kDigits))},
      .exponent = exponent - kDigits};
}

auto Shifted(const Natural& number, std::int64_t by) -> Natural {
  return number.ShiftedLeft(static_cast<std::uint32_t>(by));
}

// Brings both to the lower of their powers of two.
void Align(WholeAndPower& a, WholeAndPower& b) {
  const std::int64_t lower = std::min(a.exponent, b.exponent);
  a = {.whole = Shifted(a.whole, a.exponent - lower), .exponent = lower};
  b = {.whole = Shifted(b.whole, b.exponent - lower), .exponent = lower};
}

// Whether a real number whose bits below the point start with `words` is below
// `number` over `of`; none where the bits after them decide it.
auto IsBelowFraction(
    std::span<const std::uint64_t> words, const Natural& number,
    const Natural& of) -> std::optional<bool> {
  std::vector<std::uint64_t> lowest_first(words.begin(), words.end());
  std::ranges::reverse(lowest_first);
  const Natural start = Natural::FromWords(lowest_first);
  const Natural end =
      Shifted(number, static_cast<std::int64_t>(words.size()) * kWordBits);
  if (start * of >= end) {
    return false;
  }
  if ((start + Natural{1}) * of <= end) {
    return true;
  }
  return std::nullopt;
}

}  // namespace

auto RoundedUp(const Natural& number) -> double {
  double out = 0;
  for (const std::uint64_t word : number.Words() | std::views::reverse) {
    out = RoundedUp(std::ldexp(out, kWordBits) + static_cast<double>(word));
  }
  return out;
}

auto IsBelow(
    std::span<const std::uint64_t> words, double scale, double threshold)
    -> std::optional<bool> {
  WholeAndPower number = Exactly(threshold);
  WholeAndPower of = Exactly(scale);
  Align(number, of);
  return IsBelowFraction(words, number.whole, of.whole);
}

void ExactChance::Times(Natural by) {
  const std::span<const std::uint64_t> words = by.Words();
  if (words.size() <= 1) {
    Times(words.empty() ? std::uint64_t{0} : words.front());
    return;
  }
  // The two highest words say more than a double holds.
  const std::size_t below = words.size() - 2;
  ScaleBy(
      std::ldexp(static_cast<double>(words.back()), kWordBits) +
      static_cast<double>(words[below]));
  about_.exponent += static_cast<std::int64_t>(below) * kWordBits;
  times_naturals_.push_back(std::move(by));
}

auto ExactChance::AsFraction() const -> std::pair<Natural, Natural> {
  Natural number{1};
  Natural of{1};
  std::int64_t power = power_;
  for (const std::uint64_t by : times_) {
    number = number * Natural{by};
  }
  for (const Natural& by : times_naturals_) {
    number = number * by;
  }
  for (const double by : times_doubles_) {
    const auto [whole, exponent] = Exactly(by);
    number = number * whole;
    power += exponent;
  }
  for (const std::uint64_t by : over_) {
    of = of * Natural{by};
  }
  for (const auto& [low, high] : over_distances_) {
    WholeAndPower from = Exactly(low);
    WholeAndPower to = Exactly(high);
    Align(from, to);
    of = of * (to.whole - from.whole);
    power -= to.exponent;
  }
  return power >= 0 ? std::pair{Shifted(number, power), std::move(of)}
                    : std::pair{std::move(number), Shifted(of, -power)};
}

auto ExactChance::IsAbove(std::span<const std::uint64_t> words) const
    -> std::optional<bool> {
  const auto [number, of] = AsFraction();
  if (number > of) {
    throw InternalError(
        "ExactChance: a chance above one -- please report this as a bug");
  }
  return IsBelowFraction(words, number, of);
}

auto ExactChance::Happens(DrawRng& rng) const -> bool {
  // More than what the chance in doubles is off by, as a share of it: each
  // number it is made of rounds up to four times.
  constexpr double kRoundingsOfANumber = 0x1p-50;
  const double roundings =
      kRoundingsOfANumber *
      static_cast<double>(
          1 + times_.size() + times_naturals_.size() + times_doubles_.size() +
          over_.size() + over_distances_.size());
  // More than the first word leaves open.
  constexpr double kPastTheFirstWord = 0x1p-60;
  constexpr std::int64_t kTooSmallToTell = -1000;
  std::vector<std::uint64_t> words{NextWord(rng)};
  const double first = static_cast<double>(words.front()) * 0x1p-64;
  const double about =
      about_.exponent < kTooSmallToTell
          ? 0
          : std::ldexp(
                about_.part,
                static_cast<int>(std::min<std::int64_t>(about_.exponent, 2)));
  if (about <= 1 + roundings &&
      std::abs(first - about) > (about * roundings) + kPastTheFirstWord) {
    return first < about;
  }
  while (true) {
    if (const auto is_above = IsAbove(words)) {
      return *is_above;
    }
    words.push_back(NextWord(rng));
  }
}

}  // namespace lyra::runtime

#include "lyra/runtime/natural.hpp"

#include <algorithm>
#include <bit>
#include <compare>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kWordBits = 64;

[[noreturn]] void FailBelowZero() {
  throw InternalError(
      "Natural: a subtraction would go below zero -- please report this as "
      "a bug");
}

[[noreturn]] void FailNothingBelow() {
  throw InternalError(
      "Natural: a draw below zero -- please report this as a bug");
}

// The number `words` write, where one word holds it.
auto AsOneWord(std::span<const std::uint64_t> words)
    -> std::optional<std::uint64_t> {
  if (words.size() > 1) {
    return std::nullopt;
  }
  return words.empty() ? 0 : words.front();
}

auto WordAt(std::span<const std::uint64_t> words, std::size_t at)
    -> std::uint64_t {
  return at < words.size() ? words[at] : 0;
}

// Fills `words`, which are clear, with `length` bits of what `rng` gives next.
void DrawBits(
    DrawRng& rng, std::uint32_t length, std::span<std::uint64_t> words) {
  for (std::uint32_t i = 0; i < length; i += 32) {
    words[i / kWordBits] |= std::uint64_t{rng.NextValue()} << (i % kWordBits);
  }
  if (length % kWordBits != 0) {
    words.back() &= (std::uint64_t{1} << (length % kWordBits)) - 1;
  }
}

}  // namespace

auto Natural::Of(std::vector<std::uint64_t> words) -> Natural {
  while (!words.empty() && words.back() == 0) {
    words.pop_back();
  }
  if (const auto word = AsOneWord(words)) {
    return Natural{*word};
  }
  Natural out;
  out.held_ = std::move(words);
  return out;
}

auto Natural::FromWords(std::span<const std::uint64_t> words) -> Natural {
  while (!words.empty() && words.back() == 0) {
    words = words.first(words.size() - 1);
  }
  if (const auto word = AsOneWord(words)) {
    return Natural{*word};
  }
  return Of({words.begin(), words.end()});
}

auto Natural::BitLength() const -> std::uint32_t {
  const std::span<const std::uint64_t> words = Words();
  if (words.empty()) {
    return 0;
  }
  return static_cast<std::uint32_t>(
      (words.size() * kWordBits) -
      static_cast<std::size_t>(std::countl_zero(words.back())));
}

auto Natural::ShiftedLeft(std::uint32_t shift) const -> Natural {
  const std::span<const std::uint64_t> words = Words();
  if (words.empty()) {
    return *this;
  }
  if (std::uint64_t{BitLength()} + shift <= kWordBits) {
    return Natural{words.front() << shift};
  }
  const std::uint32_t bits = shift % kWordBits;
  std::vector<std::uint64_t> out(shift / kWordBits, 0);
  std::uint64_t carry = 0;
  for (const std::uint64_t word : words) {
    out.push_back((word << bits) | carry);
    carry = bits == 0 ? 0 : word >> (kWordBits - bits);
  }
  out.push_back(carry);
  return Of(std::move(out));
}

auto Natural::TakeLowBits(std::uint32_t count) -> std::vector<bool> {
  const std::span<const std::uint64_t> words = Words();
  std::vector<bool> out(count);
  for (std::uint32_t i = 0; i < count; ++i) {
    out[i] = ((WordAt(words, i / kWordBits) >> (i % kWordBits)) & 1U) != 0;
  }
  const std::uint32_t bits = count % kWordBits;
  std::vector<std::uint64_t> rest;
  for (std::size_t i = count / kWordBits; i < words.size(); ++i) {
    rest.push_back(
        bits == 0 ? words[i]
                  : (words[i] >> bits) |
                        (WordAt(words, i + 1) << (kWordBits - bits)));
  }
  *this = Of(std::move(rest));
  return out;
}

auto operator+(const Natural& a, const Natural& b) -> Natural {
  const std::span<const std::uint64_t> x = a.Words();
  const std::span<const std::uint64_t> y = b.Words();
  if (const auto p = AsOneWord(x), q = AsOneWord(y);
      p.has_value() && q.has_value() &&
      *p <= std::numeric_limits<std::uint64_t>::max() - *q) {
    return Natural{*p + *q};
  }
  std::vector<std::uint64_t> out(std::max(x.size(), y.size()) + 1, 0);
  std::uint64_t carry = 0;
  for (std::size_t i = 0; i + 1 < out.size(); ++i) {
    const std::uint64_t partial = WordAt(x, i) + WordAt(y, i);
    const std::uint64_t total = partial + carry;
    carry = (partial < WordAt(x, i) ? 1U : 0U) + (total < partial ? 1U : 0U);
    out[i] = total;
  }
  out.back() = carry;
  return Natural::Of(std::move(out));
}

auto operator-(const Natural& a, const Natural& b) -> Natural {
  if (a < b) {
    FailBelowZero();
  }
  const std::span<const std::uint64_t> x = a.Words();
  const std::span<const std::uint64_t> y = b.Words();
  if (const auto p = AsOneWord(x)) {
    return Natural{*p - WordAt(y, 0)};
  }
  std::vector<std::uint64_t> out(x.size(), 0);
  std::uint64_t borrow = 0;
  for (std::size_t i = 0; i < out.size(); ++i) {
    const std::uint64_t partial = x[i] - WordAt(y, i);
    out[i] = partial - borrow;
    borrow = (x[i] < WordAt(y, i) ? 1U : 0U) + (partial < borrow ? 1U : 0U);
  }
  return Natural::Of(std::move(out));
}

auto operator*(const Natural& a, const Natural& b) -> Natural {
  const std::span<const std::uint64_t> x = a.Words();
  const std::span<const std::uint64_t> y = b.Words();
  if (const auto p = AsOneWord(x), q = AsOneWord(y);
      p.has_value() && q.has_value()) {
    std::uint64_t product = 0;
    if (!__builtin_mul_overflow(*p, *q, &product)) {
      return Natural{product};
    }
  }
  // Long multiplication over half words, whose products fit a word.
  const auto halves = [](std::span<const std::uint64_t> words) {
    std::vector<std::uint64_t> out;
    out.reserve(2 * words.size());
    for (const std::uint64_t word : words) {
      out.push_back(word & 0xFFFFFFFFU);
      out.push_back(word >> 32U);
    }
    return out;
  };
  const std::vector<std::uint64_t> p = halves(x);
  const std::vector<std::uint64_t> q = halves(y);
  std::vector<std::uint64_t> product(p.size() + q.size() + 1, 0);
  for (std::size_t i = 0; i < p.size(); ++i) {
    std::uint64_t carry = 0;
    for (std::size_t j = 0; j < q.size(); ++j) {
      const std::uint64_t t = (p[i] * q[j]) + product[i + j] + carry;
      product[i + j] = t & 0xFFFFFFFFU;
      carry = t >> 32U;
    }
    product[i + q.size()] += carry;
  }
  std::vector<std::uint64_t> out;
  out.reserve(x.size() + y.size());
  for (std::size_t i = 0; i + 1 < product.size(); i += 2) {
    out.push_back(product[i] | (product[i + 1] << 32U));
  }
  return Natural::Of(std::move(out));
}

auto operator<=>(const Natural& a, const Natural& b) -> std::strong_ordering {
  const std::span<const std::uint64_t> x = a.Words();
  const std::span<const std::uint64_t> y = b.Words();
  if (x.size() != y.size()) {
    return x.size() <=> y.size();
  }
  for (std::size_t i = x.size(); i-- > 0;) {
    if (x[i] != y[i]) {
      return x[i] <=> y[i];
    }
  }
  return std::strong_ordering::equal;
}

auto Natural::DrawBelow(DrawRng& rng, const Natural& bound) -> Natural {
  if (bound.IsZero()) {
    FailNothingBelow();
  }
  // As many random bits as the bound is long, drawn again while they reach
  // it, so each round is accepted with probability above a half.
  const std::uint32_t length = bound.BitLength();
  if (const auto most = AsOneWord(bound.Words())) {
    while (true) {
      std::uint64_t word = 0;
      DrawBits(rng, length, std::span(&word, 1));
      if (word < *most) {
        return Natural{word};
      }
    }
  }
  while (true) {
    std::vector<std::uint64_t> words(bound.Words().size(), 0);
    DrawBits(rng, length, words);
    Natural drawn = Of(std::move(words));
    if (drawn < bound) {
      return drawn;
    }
  }
}

}  // namespace lyra::runtime

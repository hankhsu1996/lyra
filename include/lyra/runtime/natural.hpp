#pragma once

#include <compare>
#include <cstddef>
#include <cstdint>
#include <span>
#include <variant>
#include <vector>

#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

// A natural number of any size, for counting what a constraint admits: how
// many assignments lie below a node of a decision diagram, or how much weight a
// distribution gives the values of a range (LRM 18.5.3), neither of which a
// machine word bounds.
class Natural {
 public:
  Natural() = default;
  explicit Natural(std::uint64_t value) : held_(value) {
  }
  // The number whose words these are, least significant first.
  [[nodiscard]] static auto FromWords(std::span<const std::uint64_t> words)
      -> Natural;

  [[nodiscard]] auto IsZero() const -> bool {
    return Words().empty();
  }
  // The least significant first, with no zero word on top.
  [[nodiscard]] auto Words() const -> std::span<const std::uint64_t> {
    if (const std::uint64_t* word = std::get_if<std::uint64_t>(&held_)) {
      return {word, *word == 0 ? std::size_t{0} : std::size_t{1}};
    }
    return *std::get_if<std::vector<std::uint64_t>>(&held_);
  }
  // How many bits write the number, none for zero.
  [[nodiscard]] auto BitLength() const -> std::uint32_t;
  // The memory the number holds, itself included.
  [[nodiscard]] auto HeldBytes() const -> std::size_t {
    const auto* words = std::get_if<std::vector<std::uint64_t>>(&held_);
    return sizeof(Natural) +
           (words == nullptr ? 0 : words->capacity() * sizeof(std::uint64_t));
  }

  [[nodiscard]] auto ShiftedLeft(std::uint32_t shift) const -> Natural;
  // The low `count` bits, least significant first, taken off the number.
  [[nodiscard]] auto TakeLowBits(std::uint32_t count) -> std::vector<bool>;

  // Of numbers of one word each of these is a few instructions where it is
  // asked, as LLVM's `APInt` keeps its one-word operations.
  friend auto operator+(const Natural& a, const Natural& b) -> Natural {
    const auto* const x = std::get_if<std::uint64_t>(&a.held_);
    const auto* const y = std::get_if<std::uint64_t>(&b.held_);
    std::uint64_t sum = 0;
    return x != nullptr && y != nullptr && !__builtin_add_overflow(*x, *y, &sum)
               ? Natural{sum}
               : Sum(a, b);
  }
  // `a` less `b`, where `b` is no larger.
  friend auto operator-(const Natural& a, const Natural& b) -> Natural {
    const auto* const x = std::get_if<std::uint64_t>(&a.held_);
    const auto* const y = std::get_if<std::uint64_t>(&b.held_);
    return x != nullptr && y != nullptr && *y <= *x ? Natural{*x - *y}
                                                    : Difference(a, b);
  }
  friend auto operator*(const Natural& a, const Natural& b) -> Natural {
    const auto* const x = std::get_if<std::uint64_t>(&a.held_);
    const auto* const y = std::get_if<std::uint64_t>(&b.held_);
    std::uint64_t product = 0;
    return x != nullptr && y != nullptr &&
                   !__builtin_mul_overflow(*x, *y, &product)
               ? Natural{product}
               : Product(a, b);
  }
  friend auto operator<=>(const Natural& a, const Natural& b)
      -> std::strong_ordering {
    const auto* const x = std::get_if<std::uint64_t>(&a.held_);
    const auto* const y = std::get_if<std::uint64_t>(&b.held_);
    return x != nullptr && y != nullptr ? *x <=> *y : Compare(a, b);
  }
  friend auto operator==(const Natural& a, const Natural& b) -> bool = default;

  // A number drawn uniformly below `bound`, which is not zero.
  [[nodiscard]] static auto DrawBelow(DrawRng& rng, const Natural& bound)
      -> Natural;

 private:
  // The number of `words`, whose top ones may be zero.
  static auto Of(std::vector<std::uint64_t> words) -> Natural;
  // The operations on numbers of any length.
  static auto Sum(const Natural& a, const Natural& b) -> Natural;
  static auto Difference(const Natural& a, const Natural& b) -> Natural;
  static auto Product(const Natural& a, const Natural& b) -> Natural;
  static auto Compare(const Natural& a, const Natural& b)
      -> std::strong_ordering;

  // A number of one word is held here itself, since most counts are of few
  // values and one is made for each value drawn. The words of a longer one,
  // least significant first, end in one that is not zero.
  std::variant<std::uint64_t, std::vector<std::uint64_t>> held_;
};

}  // namespace lyra::runtime

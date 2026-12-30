#pragma once

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <limits>

namespace lyra::support {

// Some of the reads a process waits for a change of, each named by its place
// among them in the order the process states them. The compiler states in one
// what a result rests on and the run holds in one what a wait stands for, so
// both number a read here.
//
// It is as many reads as a word has bits, the last of which stands for every
// read from there on: a set holding one of those holds them all, which only
// ever makes a process wait for more.
class ReadSet {
 public:
  using Word = std::uint32_t;

  [[nodiscard]] static constexpr auto None() -> ReadSet {
    return ReadSet{0};
  }
  [[nodiscard]] static constexpr auto Every() -> ReadSet {
    return ReadSet{std::numeric_limits<Word>::max()};
  }
  // The read at `index` alone.
  [[nodiscard]] static constexpr auto Of(std::size_t index) -> ReadSet {
    constexpr std::size_t kLast = std::numeric_limits<Word>::digits - 1;
    return ReadSet{Word{1} << std::min(index, kLast)};
  }
  // The set `number` is, as compiled code hands one over.
  [[nodiscard]] static constexpr auto FromNumber(std::int64_t number)
      -> ReadSet {
    return ReadSet{static_cast<Word>(number)};
  }

  [[nodiscard]] constexpr auto AsNumber() const -> std::int64_t {
    return bits_;
  }

  [[nodiscard]] constexpr auto IsEmpty() const -> bool {
    return bits_ == 0;
  }
  // Whether some read is in both.
  [[nodiscard]] constexpr auto Meets(ReadSet other) const -> bool {
    return (bits_ & other.bits_) != 0;
  }

  constexpr auto operator|=(ReadSet other) -> ReadSet& {
    bits_ |= other.bits_;
    return *this;
  }

  auto operator==(const ReadSet&) const -> bool = default;

 private:
  explicit constexpr ReadSet(Word bits) : bits_(bits) {
  }

  Word bits_;
};

}  // namespace lyra::support

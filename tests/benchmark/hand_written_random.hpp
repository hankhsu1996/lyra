// What a case's hand-written `randomize()` draws from, and what it asks before
// it draws, written as a careful C++ programmer would to keep every guarantee
// IEEE 1800 gives a call, whether or not the program making it needs it. A
// program that dropped one would be cheaper than any implementation of the
// language can be, since a compiler building one unit cannot know what another
// does to an object.
//
// - Each object draws from a generator of its own (LRM 18.14).
// - Every value the constraints allow is as likely as every other (LRM 18.5.9).
// - Each random variable, and each constraint block, may have been switched off
//   on the object (LRM 18.8, 18.9): a variable switched off keeps its value,
//   which the constraints still have to allow.
// - A call that finds no answer says so and leaves every variable as it was
//   (LRM 18.6.3).
//
// Nothing here is Lyra's: it is the floor Lyra's `randomize()` is measured
// against, so it shares no code with Lyra's library.

#pragma once

#include <array>
#include <bit>
#include <cstdint>

namespace hand_written {

// A generator of 64 bits a step (xoshiro256++; Blackman and Vigna, ACM TOMS
// 2021), seeded by stepping another (splitmix64), as its authors advise.
class Generator {
 public:
  explicit Generator(std::uint64_t seed) {
    for (std::uint64_t& word : state_) {
      seed += 0x9E3779B97F4A7C15U;
      std::uint64_t mixed = seed;
      mixed = (mixed ^ (mixed >> 30U)) * 0xBF58476D1CE4E5B9U;
      mixed = (mixed ^ (mixed >> 27U)) * 0x94D049BB133111EBU;
      word = mixed ^ (mixed >> 31U);
    }
  }

  [[nodiscard]] auto Next() -> std::uint64_t {
    const std::uint64_t out = std::rotl(state_[0] + state_[3], 23) + state_[0];
    const std::uint64_t shifted = state_[1] << 17U;
    state_[2] ^= state_[0];
    state_[3] ^= state_[1];
    state_[1] ^= state_[2];
    state_[0] ^= state_[3];
    state_[2] ^= shifted;
    state_[3] = std::rotl(state_[3], 45);
    return out;
  }

  // A value below `count`, each as likely as the others: the high half of a
  // product, drawn again in the few cases that would favour some (Lemire, ACM
  // TOMACS 2019).
  [[nodiscard]] auto Below(std::uint32_t count) -> std::uint32_t {
    std::uint64_t product = (Next() >> 32U) * count;
    if (static_cast<std::uint32_t>(product) < count) {
      const std::uint32_t uneven = (0U - count) % count;
      while (static_cast<std::uint32_t>(product) < uneven) {
        product = (Next() >> 32U) * count;
      }
    }
    return static_cast<std::uint32_t>(product >> 32U);
  }

 private:
  std::array<std::uint64_t, 4> state_{};
};

// Which of an object's variables, or of its constraint blocks, are switched
// off, one bit each. A program here switches none, which the compiler must not
// see, so what is asked is read from memory it cannot know the value of.
class Switches {
 public:
  [[nodiscard]] auto On(std::uint32_t which) const -> bool {
    return ((off_ >> which) & 1U) == 0;
  }

 private:
  volatile std::uint32_t off_ = 0;
};

}  // namespace hand_written

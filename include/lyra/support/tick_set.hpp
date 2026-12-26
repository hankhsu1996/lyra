#pragma once

#include <cstdint>
#include <vector>

#include "lyra/support/evaluation_words.hpp"

namespace lyra::support {

// A set of ticks, each counted from the present one. Those a window, a
// repetition and any combination of them can end at are arithmetic
// progressions, with a last tick or with none, so the set is a union of those
// and takes no room for how long they are.
class TickSet {
 public:
  [[nodiscard]] auto IsEmpty() const -> bool {
    return parts_.empty();
  }
  [[nodiscard]] auto Has(std::uint64_t tick) const -> bool;
  // The first tick of a set that has one.
  [[nodiscard]] auto Least() const -> std::uint64_t;

  void Clear() {
    parts_.clear();
  }

  // Each of these adds what it says to the ticks already here, and the sets it
  // is told of are others than this one.

  // Every tick from `first` to `last`, or from `first` on where `last` is
  // `kNoLastTick`; none where `last` is before `first`.
  void AddBetween(std::uint64_t first, std::uint64_t last);
  void Add(const TickSet& other);
  // Every tick of `lhs` that many ticks after one of `rhs`.
  void AddSum(const TickSet& lhs, const TickSet& rhs);
  // Every sum of ticks of `of`, none of which is 0, of as many as `done` is
  // short of some number from `least` to `most`, or from `least` on where
  // `most` is `kNoLastTick`. Each is taken as often as it is, and none come to
  // 0.
  void AddRepeated(
      const TickSet& of, std::uint64_t done, std::uint64_t least,
      std::uint64_t most);
  // The ticks in both.
  void AddShared(const TickSet& lhs, const TickSet& rhs);
  // The later of a tick of each, whichever two those are.
  void AddLater(const TickSet& lhs, const TickSet& rhs);

  // Whether a tick is in both.
  static auto ShareAny(const TickSet& lhs, const TickSet& rhs) -> bool;

 private:
  static constexpr std::uint64_t kEndless = ~std::uint64_t{0};
  // `count` ticks, one at least, each `step` after the one before.
  struct Progression {
    std::uint64_t first;
    std::uint64_t step;
    std::uint64_t count;

    [[nodiscard]] auto Last() const -> std::uint64_t {
      return count == kEndless ? kNoLastTick : first + (step * (count - 1));
    }
    [[nodiscard]] auto Has(std::uint64_t tick) const -> bool {
      return first <= tick && tick <= Last() && (tick - first) % step == 0;
    }
    [[nodiscard]] auto Covers(const Progression& other) const -> bool {
      return Has(other.first) && other.Last() <= Last() &&
             (other.count == 1 || other.step % step == 0);
    }
    // Whether the two are one progression, or two of which one goes on from the
    // other.
    [[nodiscard]] auto GoesOn(const Progression& other) const -> bool;
  };

  void Add(Progression part);
  // Every sum of ticks of `of`, none of which is 0, however many are taken.
  void AddRepeated(const TickSet& of);
  // Every sum of `times` ticks of `of`.
  void AddRepeated(TickSet of, std::uint64_t times);
  void AddFrom(std::uint64_t from, const TickSet& of);
  void AddSum(const Progression& lhs, const Progression& rhs);
  // The first tick the two share, or `kNoLastTick`.
  static auto FirstShared(const Progression& lhs, const Progression& rhs)
      -> std::uint64_t;

  std::vector<Progression> parts_;
};

}  // namespace lyra::support

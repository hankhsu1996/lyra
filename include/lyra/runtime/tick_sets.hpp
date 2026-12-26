#pragma once

#include <cstdint>
#include <vector>

#include "lyra/support/tick_set.hpp"

namespace lyra::runtime {

// The sets of ticks the code of a property works out at one tick, each named by
// the number the call making it answers, until all of them are cleared.
class TickSets {
 public:
  TickSets() = default;
  TickSets(const TickSets&) = delete;
  auto operator=(const TickSets&) -> TickSets& = delete;
  TickSets(TickSets&&) = delete;
  auto operator=(TickSets&&) -> TickSets& = delete;
  ~TickSets() = default;

  void Clear() {
    kept_ = 0;
  }

  // The set `adds` adds ticks to, which begins with none.
  template <typename Adds>
  auto Keep(const Adds& adds) -> std::uint64_t {
    if (kept_ == sets_.size()) sets_.emplace_back();
    sets_[kept_].Clear();
    adds(sets_[kept_]);
    return kept_++;
  }

  auto Between(std::uint64_t first, std::uint64_t last) -> std::uint64_t {
    return Keep([&](support::TickSet& set) { set.AddBetween(first, last); });
  }
  auto Union(std::uint64_t lhs, std::uint64_t rhs) -> std::uint64_t {
    return Keep([&](support::TickSet& set) {
      set.Add(sets_[lhs]);
      set.Add(sets_[rhs]);
    });
  }
  auto Sum(std::uint64_t lhs, std::uint64_t rhs) -> std::uint64_t {
    return Keep(
        [&](support::TickSet& set) { set.AddSum(sets_[lhs], sets_[rhs]); });
  }
  auto Repeated(
      std::uint64_t of, std::uint64_t done, std::uint64_t least,
      std::uint64_t most) -> std::uint64_t {
    return Keep([&](support::TickSet& set) {
      set.AddRepeated(sets_[of], done, least, most);
    });
  }
  auto Shared(std::uint64_t lhs, std::uint64_t rhs) -> std::uint64_t {
    return Keep(
        [&](support::TickSet& set) { set.AddShared(sets_[lhs], sets_[rhs]); });
  }
  auto Later(std::uint64_t lhs, std::uint64_t rhs) -> std::uint64_t {
    return Keep(
        [&](support::TickSet& set) { set.AddLater(sets_[lhs], sets_[rhs]); });
  }
  [[nodiscard]] auto ShareAny(std::uint64_t lhs, std::uint64_t rhs) const
      -> bool {
    return support::TickSet::ShareAny(sets_[lhs], sets_[rhs]);
  }

 private:
  // Those past the `kept_` first are of a tick before, and stay for the room
  // they have, so a tick like another takes no memory of its own.
  std::vector<support::TickSet> sets_;
  std::uint64_t kept_ = 0;
};

}  // namespace lyra::runtime

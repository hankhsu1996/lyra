#pragma once

#include <algorithm>
#include <cstdint>
#include <numeric>
#include <vector>

namespace lyra::runtime {

// Numbers below a bound sorted into classes by joining two at a time
// (union-find; Tarjan, JACM 1975), a class named by the least number in it, so
// that its name does not depend on the order of the joins.
class EquivalenceClasses {
 public:
  explicit EquivalenceClasses(std::uint32_t count) : above_(count) {
    std::ranges::iota(above_, 0U);
  }

  [[nodiscard]] auto LeaderOf(std::uint32_t member) -> std::uint32_t {
    while (above_[member] != member) {
      above_[member] = above_[above_[member]];
      member = above_[member];
    }
    return member;
  }

  // The leader of each number's class, by the number.
  [[nodiscard]] auto Leaders() -> std::vector<std::uint32_t> {
    std::vector<std::uint32_t> leaders(above_.size());
    for (std::uint32_t member = 0; member < leaders.size(); ++member) {
      leaders[member] = LeaderOf(member);
    }
    return leaders;
  }

  void Join(std::uint32_t a, std::uint32_t b) {
    const std::uint32_t of_a = LeaderOf(a);
    const std::uint32_t of_b = LeaderOf(b);
    above_[std::max(of_a, of_b)] = std::min(of_a, of_b);
  }

 private:
  std::vector<std::uint32_t> above_;
};

}  // namespace lyra::runtime

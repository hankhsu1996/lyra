#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <optional>
#include <span>
#include <string>
#include <vector>

namespace lyra::test {

// The parities a tally of draws of `numbers` numbers looks at, each as the bits
// of each number that enter it.
auto ParitiesLookedAt(std::size_t numbers)
    -> std::vector<std::vector<std::uint64_t>>;

// How often a sampler's draws, each some numbers in a fixed order, look each
// way they are looked at: how large each number is, how many ones it has, how
// it compares with the one before it and with what it was a draw ago, which
// parity some of the bits have, and which of a few classes the whole falls in.
//
// Two samplers of one distribution look alike each way, so where they do not,
// one of them is wrong. Where they do, nothing is said of a way not looked at.
class DrawTally {
 public:
  // Draws of `pilot` say where the cells of a number's size begin, so that
  // each cell is due about as often.
  explicit DrawTally(const std::function<std::vector<std::uint64_t>()>& pilot);

  void Add(std::span<const std::uint64_t> drawn);

  // The way in which this and `other`, a copy of it before either was added to
  // and of as many draws since, differ the most, in words, where that is more
  // than two samplers of one distribution do.
  [[nodiscard]] auto DifferenceFrom(const DrawTally& other) const
      -> std::optional<std::string>;

 private:
  // One way of looking, and how often each of its cells was seen.
  struct Statistic {
    std::string name;
    std::vector<double> seen;
  };

  // Where each number's cells begin past the first, in order.
  std::vector<std::vector<std::uint64_t>> begins_;
  std::vector<std::vector<std::uint64_t>> parities_;
  std::vector<Statistic> statistics_;
  std::vector<std::uint64_t> last_;
};

}  // namespace lyra::test

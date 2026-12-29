#include "tests/framework/draw_tally.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <optional>
#include <random>
#include <ranges>
#include <span>
#include <string>
#include <utility>
#include <vector>

#include "tests/framework/chi_squared.hpp"

namespace lyra::test {

namespace {

constexpr std::size_t kPilotDraws = 4096;
constexpr std::size_t kSizeCells = 64;
constexpr std::size_t kParities = 64;
constexpr std::size_t kWholeCells = 64;
// Pearson's test is an approximation that holds where a cell is due a few
// times or more, so cells due less often are taken together.
constexpr double kLeastDue = 8;
// A normal variable is past this once in some ten million, and all the forms
// together are looked at in some ten thousand ways.
constexpr double kMostDeviate = 5.3;

// The cell of three that a number falls in beside another: less than it, the
// same, or greater.
auto ComparisonCell(std::uint64_t one, std::uint64_t other) -> std::size_t {
  return (one >= other ? 1U : 0U) + (one > other ? 1U : 0U);
}

// The two tallies as Pearson's test of one against what is due takes them. Of
// draws of two samplers, `a` and `b` of a cell, its term is
// `(a - b)^2 / (a + b)`, which is that of `2a` where `a + b` is due.
auto CellsOf(std::span<const double> one, std::span<const double> other)
    -> std::vector<Cell> {
  std::vector<Cell> cells;
  Cell open;
  for (std::size_t i = 0; i < one.size(); ++i) {
    open.expected += one[i] + other[i];
    open.seen += 2 * one[i];
    if (open.expected >= 2 * kLeastDue) {
      cells.push_back(open);
      open = {};
    }
  }
  if (!cells.empty()) {
    cells.back().expected += open.expected;
    cells.back().seen += open.seen;
  }
  return cells;
}

}  // namespace

auto ParitiesLookedAt(std::size_t numbers)
    -> std::vector<std::vector<std::uint64_t>> {
  std::mt19937_64 bits{1};
  std::vector<std::vector<std::uint64_t>> parities(
      kParities, std::vector<std::uint64_t>(numbers));
  for (std::vector<std::uint64_t>& parity : parities) {
    std::ranges::generate(parity, std::ref(bits));
  }
  return parities;
}

DrawTally::DrawTally(const std::function<std::vector<std::uint64_t>()>& pilot) {
  std::vector<std::vector<std::uint64_t>> by_number;
  for (std::size_t n = 0; n < kPilotDraws; ++n) {
    const std::vector<std::uint64_t> drawn = pilot();
    by_number.resize(drawn.size());
    for (std::size_t i = 0; i < drawn.size(); ++i) {
      by_number[i].push_back(drawn[i]);
    }
  }
  for (std::vector<std::uint64_t>& values : by_number) {
    std::ranges::sort(values);
    std::vector<std::uint64_t> begins;
    for (std::size_t cell = 1; cell < kSizeCells; ++cell) {
      begins.push_back(values[cell * kPilotDraws / kSizeCells]);
    }
    const auto repeated = std::ranges::unique(begins);
    begins.erase(repeated.begin(), repeated.end());
    begins_.push_back(std::move(begins));
  }
  parities_ = ParitiesLookedAt(by_number.size());
  for (std::size_t i = 0; i < begins_.size(); ++i) {
    statistics_.push_back(
        {.name = std::format("how large number {} is", i),
         .seen = std::vector<double>(begins_[i].size() + 1, 0)});
    statistics_.push_back(
        {.name = std::format("how many ones number {} has", i),
         .seen = std::vector<double>(65, 0)});
    statistics_.push_back(
        {.name = std::format("number {} beside the one before it", i),
         .seen = std::vector<double>(3, 0)});
    statistics_.push_back(
        {.name = std::format("number {} beside what it was a draw ago", i),
         .seen = std::vector<double>(3, 0)});
  }
  for (std::size_t n = 0; n < kParities; ++n) {
    statistics_.push_back(
        {.name = std::format("parity {} of the bits", n),
         .seen = std::vector<double>(2, 0)});
  }
  statistics_.push_back(
      {.name = "which answer it is",
       .seen = std::vector<double>(kWholeCells, 0)});
}

void DrawTally::Add(std::span<const std::uint64_t> drawn) {
  auto statistic = statistics_.begin();
  const auto saw = [&](std::size_t cell) {
    ++statistic->seen[cell];
    ++statistic;
  };
  std::uint64_t whole = 0;
  for (std::size_t i = 0; i < drawn.size(); ++i) {
    saw(static_cast<std::size_t>(
        std::ranges::upper_bound(begins_[i], drawn[i]) - begins_[i].begin()));
    saw(static_cast<std::size_t>(std::popcount(drawn[i])));
    saw(i == 0 ? 1 : ComparisonCell(drawn[i], drawn[i - 1]));
    saw(last_.empty() ? 1 : ComparisonCell(drawn[i], last_[i]));
    // An odd multiplier near 2^64 over the golden ratio spreads what differs
    // in any bit over the high ones (Knuth, TAOCP 6.4).
    whole = (std::rotl(whole, 5) ^ drawn[i]) * 0x9e3779b97f4a7c15U;
  }
  for (const std::vector<std::uint64_t>& parity : parities_) {
    std::uint64_t odd = 0;
    for (std::size_t i = 0; i < drawn.size(); ++i) {
      odd ^= parity[i] & drawn[i];
    }
    saw(static_cast<std::size_t>(std::popcount(odd)) % 2);
  }
  saw(whole / ((~std::uint64_t{0} / kWholeCells) + 1));
  last_.assign(drawn.begin(), drawn.end());
}

auto DrawTally::DifferenceFrom(const DrawTally& other) const
    -> std::optional<std::string> {
  double most = kMostDeviate;
  std::optional<std::string> found;
  for (const auto& [mine, theirs] :
       std::views::zip(statistics_, other.statistics_)) {
    const std::vector<Cell> cells = CellsOf(mine.seen, theirs.seen);
    // One cell holds every draw of both, which says nothing.
    if (cells.size() < 2) {
      continue;
    }
    if (const double deviate = ChiSquaredDeviate(cells); deviate > most) {
      most = deviate;
      found = std::format("{}, by {:.1f}", mine.name, deviate);
    }
  }
  return found;
}

}  // namespace lyra::test

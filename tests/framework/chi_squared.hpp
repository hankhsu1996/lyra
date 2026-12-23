#pragma once

#include <span>

namespace lyra::test {

// One outcome of a draw made many times: how often it is due, and how often it
// came up.
struct Cell {
  double expected = 0;
  double seen = 0;
};

// How far `cells`, two or more of them, are from what is due, by Pearson's
// chi-squared test: in standard deviations of a normal variable, which draws
// made as they are due exceed as seldom as such a variable does (Wilson and
// Hilferty's approximation of the test's tail).
auto ChiSquaredDeviate(std::span<const Cell> cells) -> double;

}  // namespace lyra::test

#include "tests/framework/chi_squared.hpp"

#include <cmath>
#include <span>

namespace lyra::test {

auto ChiSquaredDeviate(std::span<const Cell> cells) -> double {
  double squares = 0;
  for (const Cell& cell : cells) {
    const double off = cell.seen - cell.expected;
    squares += off * off / cell.expected;
  }
  const auto free = static_cast<double>(cells.size() - 1);
  const double spread = 2 / (9 * free);
  return (std::cbrt(squares / free) - (1 - spread)) / std::sqrt(spread);
}

}  // namespace lyra::test

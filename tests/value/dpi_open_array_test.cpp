#include "lyra/value/dpi_open_array.hpp"

#include <array>
#include <cstdint>
#include <gtest/gtest.h>

#include "svdpi.h"

namespace {

using lyra::value::DpiOpenArray;

// What the queries answer of one dimension (LRM Annex H.12.2).
struct Facts {
  int left;
  int right;
  int low;
  int high;
  int increment;
  int size;

  auto operator==(const Facts&) const -> bool = default;
};

auto FactsOf(svOpenArrayHandle handle, int dimension) -> Facts {
  return Facts{
      .left = svLeft(handle, dimension),
      .right = svRight(handle, dimension),
      .low = svLow(handle, dimension),
      .high = svHigh(handle, dimension),
      .increment = svIncrement(handle, dimension),
      .size = svSize(handle, dimension)};
}

// LRM 20.7 answers 'x of a dimension an array does not have, which a C int
// cannot hold, so a query answers as of a dimension holding nothing: a walk
// from its low bound to its high one visits no index.
TEST(DpiOpenArrayTest, ADimensionThatDoesNotExistHoldsNothing) {
  constexpr Facts kNothing{
      .left = 0, .right = -1, .low = 0, .high = -1, .increment = -1, .size = 0};
  constexpr std::array<std::int64_t, 3> kZeroToThree{0, 3, -1};
  DpiOpenArray reals(
      kZeroToThree, sizeof(double), alignof(double), 0, false, false);

  EXPECT_EQ(FactsOf(reals.Handle(), 1).size, 4);
  EXPECT_EQ(FactsOf(reals.Handle(), 2), kNothing);
  EXPECT_EQ(FactsOf(reals.Handle(), -1), kNothing);
  // An element with no packed part.
  EXPECT_EQ(FactsOf(reals.Handle(), 0), kNothing);
  EXPECT_EQ(FactsOf(nullptr, 1), kNothing);
}

}  // namespace

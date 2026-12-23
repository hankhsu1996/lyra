#include "lyra/value/tuple.hpp"

#include <array>
#include <cstddef>
#include <gtest/gtest.h>
#include <stdexcept>
#include <utility>
#include <vector>

namespace lyra::value {
namespace {

// A structure may declare more members than a compiler lets one expression
// range over (LRM 7.2 bounds no count), so a product of that many components is
// built from that many values like any other.
template <std::size_t>
using IntAt = int;

template <typename Positions>
struct ProductOfPositions;

template <std::size_t... I>
struct ProductOfPositions<std::index_sequence<I...>> {
  static auto Build() {
    return Tuple<IntAt<I>...>{{{static_cast<int>(I)}...}};
  }

  // Every component read, as emitted code reaches each member, into a list
  // rather than by one expression over all of them.
  static auto ReadEvery(const Tuple<IntAt<I>...>& product)
      -> std::array<int, sizeof...(I)> {
    return {product.template Component<I>()...};
  }
};

// One past the deepest nesting either compiler allows by default, clang's
// 1,024 instantiations.
constexpr std::size_t kMoreThanAnyNesting = 1025;

TEST(Tuple, BuildsAProductOfMoreComponentsThanAnExpressionMayRangeOver) {
  using Product =
      ProductOfPositions<std::make_index_sequence<kMoreThanAnyNesting>>;
  auto product = Product::Build();
  const std::array<int, kMoreThanAnyNesting> read = Product::ReadEvery(product);
  for (std::size_t i = 0; i < read.size(); ++i) {
    EXPECT_EQ(read.at(i), static_cast<int>(i));
  }
  product.Component<kMoreThanAnyNesting - 1>() = 5;
  EXPECT_EQ(std::move(product).Component<kMoreThanAnyNesting - 1>(), 5);
}

// Building from one value that is itself the product is a copy of it, never
// the product taken as its one component's value.
TEST(Tuple, CopiesAProductOfOneComponent) {
  const Tuple<int> product{7};
  const Tuple<int> copy{product};
  EXPECT_EQ(copy.Component<0>(), 7);
}

// A product is built from a product as its one component where that is the
// component's type.
TEST(Tuple, HoldsAProductAsItsOneComponent) {
  const Tuple<int> inner{7};
  const Tuple<Tuple<int>> outer{inner};
  EXPECT_EQ(outer.Component<0>().Component<0>(), 7);
}

// A tagged union's `void` member is held as a product of no components (LRM
// 7.3.2), which stands in a product as any other value does.
TEST(Tuple, HoldsAnEmptyProductBesideAnotherComponent) {
  const Tuple<Tuple<>, int> product{{{Tuple<>{}}, {4}}};
  EXPECT_EQ(product.Component<1>(), 4);
}

// What happened to the values of a build: which were made, in what order, how
// many were copied or moved on the way, and how many are still held.
struct Record {
  std::vector<int> made;
  int passed_on = 0;
  int held = 0;
};

class Part {
 public:
  // A component type has a default, which no build recorded here makes.
  Part() = default;
  Part(Record& record, int number) : record_(&record) {
    if (number < 0) {
      throw std::runtime_error("a part whose value cannot be made");
    }
    record.made.push_back(number);
    ++record.held;
  }
  Part(const Part& other) : record_(other.record_) {
    PassedOn();
  }
  Part(Part&& other) noexcept : record_(other.record_) {
    PassedOn();
  }
  auto operator=(const Part&) -> Part& = delete;
  auto operator=(Part&&) -> Part& = delete;
  ~Part() {
    if (record_ != nullptr) --record_->held;
  }

 private:
  void PassedOn() {
    if (record_ == nullptr) return;
    ++record_->passed_on;
    ++record_->held;
  }

  Record* record_ = nullptr;
};

using Pair = Tuple<Part, Part>;
using Nested = Tuple<Part, Pair>;

TEST(Tuple, MakesEachPartOnceWhereItIsKeptAndInOrder) {
  Record record;
  const Nested built{
      {{Part(record, 1)}, {Pair{{{Part(record, 2)}, {Part(record, 3)}}}}}};
  EXPECT_EQ(record.made, (std::vector<int>{1, 2, 3}));
  EXPECT_EQ(record.passed_on, 0);
  EXPECT_EQ(record.held, 3);
}

TEST(Tuple, EndsThePartsAlreadyMadeWhenALaterOneThrows) {
  Record record;
  const auto build = [&] {
    return Nested{
        {{Part(record, 1)}, {Pair{{{Part(record, 2)}, {Part(record, -1)}}}}}};
  };
  EXPECT_THROW(static_cast<void>(build()), std::runtime_error);
  EXPECT_EQ(record.made, (std::vector<int>{1, 2}));
  EXPECT_EQ(record.held, 0);
}

}  // namespace
}  // namespace lyra::value

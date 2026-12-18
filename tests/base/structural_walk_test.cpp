#include "lyra/base/structural_walk.hpp"

#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <gtest/gtest.h>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/fields.hpp"
#include "lyra/base/id.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/base/translation.hpp"

namespace {

// What a walk handed over, one entry per number, text or interpreted value.
class Recorder {
 public:
  void AddNumber(std::uint64_t value) {
    seen_.push_back(std::format("{}", value));
  }
  void AddText(std::string_view text) {
    seen_.push_back(std::format("'{}'", text));
  }

  [[nodiscard]] auto Seen() const -> const std::vector<std::string>& {
    return seen_;
  }

 private:
  std::vector<std::string> seen_;
};

template <typename T>
auto Walked(const T& value) -> std::vector<std::string> {
  Recorder recorder;
  lyra::base::WalkStructure(recorder, value);
  return recorder.Seen();
}

// One aggregate per count of members, each member holding its own position, so
// a walk handing every member over once and in order hands over 0, 1, 2, ...
struct Of1 {
  int a0 = 0;
};
struct Of2 {
  int a0 = 0, a1 = 1;
};
struct Of3 {
  int a0 = 0, a1 = 1, a2 = 2;
};
struct Of4 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3;
};
struct Of5 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4;
};
struct Of6 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5;
};
struct Of7 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6;
};
struct Of8 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7;
};
struct Of9 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8;
};
struct Of10 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9;
};
struct Of11 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10;
};
struct Of12 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11;
};
struct Of13 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12;
};
struct Of14 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13;
};
struct Of15 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14;
};
struct Of16 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15;
};
struct Of17 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16;
};
struct Of18 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17;
};
struct Of19 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18;
};
struct Of20 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19;
};
struct Of21 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20;
};
struct Of22 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21;
};
struct Of23 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22;
};
struct Of24 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23;
};
struct Of25 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24;
};
struct Of26 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25;
};
struct Of27 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26;
};
struct Of28 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27;
};
struct Of29 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28;
};
struct Of30 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28, a29 = 29;
};
struct Of31 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28, a29 = 29,
      a30 = 30;
};
struct Of32 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28, a29 = 29,
      a30 = 30, a31 = 31;
};
struct Of33 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28, a29 = 29,
      a30 = 30, a31 = 31, a32 = 32;
};
struct Of34 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28, a29 = 29,
      a30 = 30, a31 = 31, a32 = 32, a33 = 33;
};
struct Of35 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28, a29 = 29,
      a30 = 30, a31 = 31, a32 = 32, a33 = 33, a34 = 34;
};
struct Of36 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28, a29 = 29,
      a30 = 30, a31 = 31, a32 = 32, a33 = 33, a34 = 34, a35 = 35;
};
struct Of37 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28, a29 = 29,
      a30 = 30, a31 = 31, a32 = 32, a33 = 33, a34 = 34, a35 = 35, a36 = 36;
};
struct Of38 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28, a29 = 29,
      a30 = 30, a31 = 31, a32 = 32, a33 = 33, a34 = 34, a35 = 35, a36 = 36,
      a37 = 37;
};
struct Of39 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28, a29 = 29,
      a30 = 30, a31 = 31, a32 = 32, a33 = 33, a34 = 34, a35 = 35, a36 = 36,
      a37 = 37, a38 = 38;
};
struct Of40 {
  int a0 = 0, a1 = 1, a2 = 2, a3 = 3, a4 = 4, a5 = 5, a6 = 6, a7 = 7, a8 = 8,
      a9 = 9, a10 = 10, a11 = 11, a12 = 12, a13 = 13, a14 = 14, a15 = 15,
      a16 = 16, a17 = 17, a18 = 18, a19 = 19, a20 = 20, a21 = 21, a22 = 22,
      a23 = 23, a24 = 24, a25 = 25, a26 = 26, a27 = 27, a28 = 28, a29 = 29,
      a30 = 30, a31 = 31, a32 = 32, a33 = 33, a34 = 34, a35 = 35, a36 = 36,
      a37 = 37, a38 = 38, a39 = 39;
};

template <typename T>
void ExpectEachFieldOnceInOrder(std::size_t count) {
  std::vector<std::string> expected;
  for (std::size_t at = 0; at < count; ++at) {
    expected.push_back(std::format("{}", at));
  }
  EXPECT_EQ(lyra::base::kFieldCount<T>, count);
  EXPECT_EQ(Walked(T{}), expected) << "an aggregate of " << count << " members";
}

TEST(StructuralWalk, HandsOverEveryMemberOnceAndInOrderAtEveryCount) {
  ExpectEachFieldOnceInOrder<Of1>(1);
  ExpectEachFieldOnceInOrder<Of2>(2);
  ExpectEachFieldOnceInOrder<Of3>(3);
  ExpectEachFieldOnceInOrder<Of4>(4);
  ExpectEachFieldOnceInOrder<Of5>(5);
  ExpectEachFieldOnceInOrder<Of6>(6);
  ExpectEachFieldOnceInOrder<Of7>(7);
  ExpectEachFieldOnceInOrder<Of8>(8);
  ExpectEachFieldOnceInOrder<Of9>(9);
  ExpectEachFieldOnceInOrder<Of10>(10);
  ExpectEachFieldOnceInOrder<Of11>(11);
  ExpectEachFieldOnceInOrder<Of12>(12);
  ExpectEachFieldOnceInOrder<Of13>(13);
  ExpectEachFieldOnceInOrder<Of14>(14);
  ExpectEachFieldOnceInOrder<Of15>(15);
  ExpectEachFieldOnceInOrder<Of16>(16);
  ExpectEachFieldOnceInOrder<Of17>(17);
  ExpectEachFieldOnceInOrder<Of18>(18);
  ExpectEachFieldOnceInOrder<Of19>(19);
  ExpectEachFieldOnceInOrder<Of20>(20);
  ExpectEachFieldOnceInOrder<Of21>(21);
  ExpectEachFieldOnceInOrder<Of22>(22);
  ExpectEachFieldOnceInOrder<Of23>(23);
  ExpectEachFieldOnceInOrder<Of24>(24);
  ExpectEachFieldOnceInOrder<Of25>(25);
  ExpectEachFieldOnceInOrder<Of26>(26);
  ExpectEachFieldOnceInOrder<Of27>(27);
  ExpectEachFieldOnceInOrder<Of28>(28);
  ExpectEachFieldOnceInOrder<Of29>(29);
  ExpectEachFieldOnceInOrder<Of30>(30);
  ExpectEachFieldOnceInOrder<Of31>(31);
  ExpectEachFieldOnceInOrder<Of32>(32);
  ExpectEachFieldOnceInOrder<Of33>(33);
  ExpectEachFieldOnceInOrder<Of34>(34);
  ExpectEachFieldOnceInOrder<Of35>(35);
  ExpectEachFieldOnceInOrder<Of36>(36);
  ExpectEachFieldOnceInOrder<Of37>(37);
  ExpectEachFieldOnceInOrder<Of38>(38);
  ExpectEachFieldOnceInOrder<Of39>(39);
  ExpectEachFieldOnceInOrder<Of40>(40);
}

struct Nothing {
  auto operator==(const Nothing&) const -> bool = default;
};

TEST(StructuralWalk, HandsOverNothingOfAnEmptyType) {
  EXPECT_EQ(lyra::base::kFieldCount<Nothing>, 0U);
  EXPECT_TRUE(Walked(Nothing{}).empty());
}

// A class keeping its members to itself, as a pool does to hold its invariant.
class Kept {
 public:
  static constexpr std::size_t kFieldCount = 2;

  Kept(int count, std::string name) : count_(count), name_(std::move(name)) {
  }

  auto operator==(const Kept&) const -> bool = default;

 private:
  friend struct lyra::base::FieldAccess;

  int count_;
  std::string name_;
};

TEST(StructuralWalk, ReachesThePrivateMembersOfAClassThatStatesItsCount) {
  const std::vector<std::string> walked = Walked(Kept{7, "x"});
  EXPECT_EQ(walked.size(), Kept::kFieldCount);
  EXPECT_EQ(walked, (std::vector<std::string>{"7", "'x'"}));
}

struct Nested {
  std::vector<std::vector<int>> runs;
};

TEST(StructuralWalk, StatesHowManyBeforeWhatCouldHoldMoreOrFewer) {
  EXPECT_NE(Walked(Nested{{{1}, {2, 3}}}), Walked(Nested{{{1, 2}, {3}}}));
  EXPECT_NE(Walked(std::optional<int>{}), Walked(std::optional<int>{0}));
  EXPECT_NE(
      Walked(std::variant<int, unsigned>{0}),
      Walked(std::variant<int, unsigned>{0U}));
  EXPECT_NE(
      Walked(std::pair<std::string, std::string>{"ab", "c"}),
      Walked(std::pair<std::string, std::string>{"a", "bc"}));
}

using NameId = lyra::base::Id<struct NameIdTag>;

using Names = lyra::base::Interner<std::string, NameId, std::hash<std::string>>;

TEST(StructuralWalk, ReadsAPoolByWhatItHoldsInOrder) {
  Names one;
  one.Intern("a");
  one.Intern("b");
  one.Intern("a");
  Names same;
  same.Intern("a");
  same.Intern("b");
  Names reordered;
  reordered.Intern("b");
  reordered.Intern("a");

  EXPECT_EQ(Walked(one), (std::vector<std::string>{"2", "'a'", "'b'"}));
  EXPECT_EQ(Walked(one), Walked(same));
  EXPECT_NE(Walked(one), Walked(reordered));

  lyra::base::Arena<std::string, NameId> arena;
  arena.Add("a");
  arena.Add("a");
  EXPECT_EQ(Walked(arena), (std::vector<std::string>{"2", "'a'", "'a'"}));

  lyra::base::Registry<std::string, NameId> waiting;
  const NameId first = waiting.Declare();
  waiting.Add("b");
  lyra::base::Registry<std::string, NameId> complete;
  complete.Add("a");
  complete.Add("b");
  EXPECT_NE(Walked(waiting), Walked(complete));
  waiting.Define(first, "a");
  EXPECT_EQ(Walked(waiting), Walked(complete));

  // A translation is read by how many entities it answers for as well as by
  // the answers given so far.
  using Translation = lyra::base::Translation<NameId, std::string>;
  Translation of_two(2);
  of_two.Append("a");
  Translation of_three(3);
  of_three.Append("a");
  EXPECT_NE(Walked(of_two), Walked(of_three));
  EXPECT_NE(
      Walked(Translation(2, {"a", "b"})), Walked(Translation(2, {"a", "c"})));
}

struct Tag {
  int value = 0;
};
struct LooksLikeTag {
  int value = 0;
};
struct Tagged {
  Tag tag;
  LooksLikeTag other;
};

// Reads a tag by a word of its own, and nothing else.
class TagReader : public Recorder {
 public:
  void Interpret(const Tag& tag) {
    AddText(std::format("tag {}", tag.value));
  }
  template <typename T>
  void Interpret(const T&) = delete;
};

TEST(StructuralWalk, LeavesToTheVisitorOnlyTheTypesItReads) {
  TagReader reader;
  lyra::base::WalkStructure(
      reader,
      Tagged{.tag = Tag{.value = 3}, .other = LooksLikeTag{.value = 4}});
  EXPECT_EQ(reader.Seen(), (std::vector<std::string>{"'tag 3'", "4"}));
}

using RowId = lyra::base::Id<struct RowIdTag>;

struct Row {
  RowId id;
  int count = 0;
};

// Reads a row's id by a word of its own. A visitor stating no reading of an id
// kind does not compile against a value holding one.
class RowReader : public Recorder {
 public:
  void Interpret(RowId id) {
    AddText(std::format("row {}", id.value));
  }
  template <typename T>
  void Interpret(const T&) = delete;
};

TEST(StructuralWalk, HandsAnIdToTheVisitorRatherThanItsNumber) {
  RowReader reader;
  lyra::base::WalkStructure(reader, Row{.id = RowId{5}, .count = 6});
  EXPECT_EQ(reader.Seen(), (std::vector<std::string>{"'row 5'", "6"}));
}

}  // namespace

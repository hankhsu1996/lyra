#include "lyra/support/tick_set.hpp"

#include <algorithm>
#include <cstdint>
#include <gtest/gtest.h>
#include <iterator>
#include <random>
#include <set>
#include <utility>

#include "lyra/runtime/tick_sets.hpp"
#include "lyra/support/evaluation_words.hpp"

namespace {

using lyra::runtime::TickSets;
using lyra::support::kNoLastTick;
using lyra::support::TickSet;

// A set beside the ticks of it before `kEnd`, told one by one. The windows
// drawn begin early, so what a set is there says what it is after.
constexpr std::uint64_t kEnd = 120;

struct Listed {
  TickSet set;
  std::set<std::uint64_t> ticks;
};

auto Agrees(const Listed& of) -> testing::AssertionResult {
  for (std::uint64_t tick = 0; tick < kEnd; ++tick) {
    if (of.set.Has(tick) != of.ticks.contains(tick)) {
      return testing::AssertionFailure() << "tick " << tick;
    }
  }
  return testing::AssertionSuccess();
}

auto Between(std::uint64_t first, std::uint64_t last) -> Listed {
  Listed of;
  of.set.AddBetween(first, last);
  for (std::uint64_t tick = first; tick < kEnd && tick <= last; ++tick) {
    of.ticks.insert(tick);
  }
  return of;
}

auto Sum(const Listed& lhs, const Listed& rhs) -> Listed {
  Listed of;
  of.set.AddSum(lhs.set, rhs.set);
  for (const std::uint64_t left : lhs.ticks) {
    for (const std::uint64_t right : rhs.ticks) {
      if (left + right < kEnd) of.ticks.insert(left + right);
    }
  }
  return of;
}

auto Union(const Listed& lhs, const Listed& rhs) -> Listed {
  Listed of = lhs;
  of.set.Add(rhs.set);
  of.ticks.insert(rhs.ticks.begin(), rhs.ticks.end());
  return of;
}

auto Repeated(
    const Listed& one, std::uint64_t done, std::uint64_t least,
    std::uint64_t most) -> Listed {
  const Listed more = Sum(one, Between(1, 1));
  Listed of;
  of.set.AddRepeated(more.set, done, least, most);
  std::set<std::uint64_t> sums{0};
  for (std::uint64_t taken = done; taken <= most && !sums.empty(); ++taken) {
    if (taken >= least) of.ticks.insert(sums.begin(), sums.end());
    std::set<std::uint64_t> next;
    for (const std::uint64_t sum : sums) {
      for (const std::uint64_t tick : more.ticks) {
        if (sum + tick < kEnd) next.insert(sum + tick);
      }
    }
    sums = std::move(next);
  }
  return of;
}

auto Shared(const Listed& lhs, const Listed& rhs) -> Listed {
  Listed of;
  of.set.AddShared(lhs.set, rhs.set);
  std::ranges::set_intersection(
      lhs.ticks, rhs.ticks, std::inserter(of.ticks, of.ticks.end()));
  return of;
}

auto Later(const Listed& lhs, const Listed& rhs) -> Listed {
  Listed of;
  of.set.AddLater(lhs.set, rhs.set);
  for (const std::uint64_t left : lhs.ticks) {
    for (const std::uint64_t right : rhs.ticks) {
      of.ticks.insert(std::max(left, right));
    }
  }
  return of;
}

auto Drawn(std::mt19937& random, int depth) -> Listed {
  const auto below = [&random](std::uint32_t count) {
    return random() % count;
  };
  if (depth == 0 || below(4) == 0) {
    const std::uint64_t first = below(5);
    if (below(4) == 0) return Between(first, kNoLastTick);
    return Between(first, first + below(3));
  }
  const auto part = [&] { return Drawn(random, depth - 1); };
  switch (below(5)) {
    case 0: {
      const std::uint64_t least = below(4);
      const std::uint64_t most = below(2) == 0 ? kNoLastTick : least + below(3);
      const std::uint64_t done = below(5);
      return Repeated(part(), done, least, most);
    }
    case 1: {
      const Listed lhs = part();
      return Union(lhs, part());
    }
    case 2: {
      const Listed lhs = part();
      return Shared(lhs, part());
    }
    case 3: {
      const Listed lhs = part();
      return Later(lhs, part());
    }
    default: {
      const Listed lhs = part();
      return Sum(lhs, part());
    }
  }
}

TEST(TickSet, IsWhatItsTicksToldOneByOneAre) {
  std::mt19937 random(1);
  int periodic = 0;
  int apart = 0;
  for (int k = 0; k < 2000; ++k) {
    const Listed lhs = Drawn(random, 4);
    const Listed rhs = Drawn(random, 3);
    ASSERT_TRUE(Agrees(lhs)) << "set " << k;
    const Listed both = Shared(lhs, rhs);
    ASSERT_TRUE(Agrees(both)) << "shared " << k;
    ASSERT_EQ(TickSet::ShareAny(lhs.set, rhs.set), !both.set.IsEmpty());
    ASSERT_TRUE(both.ticks.empty() || !both.set.IsEmpty());
    if (!lhs.ticks.empty() && !rhs.ticks.empty() && both.set.IsEmpty()) {
      ++apart;
    }
    const bool endless = lhs.set.Has(1000) || lhs.set.Has(1001);
    if (endless && !(lhs.set.Has(1000) && lhs.set.Has(1001))) ++periodic;
  }
  EXPECT_GT(periodic, 20);
  EXPECT_GT(apart, 200);
}

TEST(TickSet, TakesNoLongerForLongerWindows) {
  TickSets sets;
  const std::uint64_t wide = sets.Between(1'000'000'000, 4'000'000'000);
  const std::uint64_t later = sets.Sum(wide, sets.Between(5, 5));
  const auto has = [&sets](std::uint64_t set, std::uint64_t tick) {
    return sets.ShareAny(set, sets.Between(tick, tick));
  };
  EXPECT_FALSE(has(later, 1'000'000'004));
  EXPECT_TRUE(has(later, 1'000'000'005));
  EXPECT_TRUE(has(later, 4'000'000'005));
  EXPECT_FALSE(has(later, 4'000'000'006));
  const std::uint64_t every = sets.Repeated(
      sets.Between(3'000'000'000, 3'000'000'000), 0, 0, kNoLastTick);
  EXPECT_FALSE(sets.ShareAny(every, sets.Between(1, 2'999'999'999)));
  EXPECT_TRUE(sets.ShareAny(every, wide));
  const std::uint64_t some =
      sets.Repeated(sets.Between(2, 3), 5, 1'000'000, 2'000'000);
  EXPECT_FALSE(has(some, 1'999'989));
  EXPECT_TRUE(has(some, 1'999'990));
  EXPECT_TRUE(has(some, 5'999'985));
  EXPECT_FALSE(has(some, 5'999'986));
}

// A set worked out where one of an earlier tick was has none of its ticks.
TEST(TickSets, OneKeptAfterClearingHasOnlyItsOwnTicks) {
  TickSets sets;
  sets.Between(1, 9);
  sets.Clear();
  const std::uint64_t kept = sets.Between(20, 21);
  EXPECT_FALSE(sets.ShareAny(kept, sets.Between(0, 19)));
  EXPECT_TRUE(sets.ShareAny(kept, sets.Between(21, 30)));
}

}  // namespace

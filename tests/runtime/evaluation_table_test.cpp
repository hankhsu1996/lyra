#include "lyra/runtime/evaluation_table.hpp"

#include <algorithm>
#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <map>
#include <random>
#include <set>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/tick_sets.hpp"
#include "lyra/support/evaluation_words.hpp"

namespace {

using lyra::runtime::EvaluationTable;
using lyra::runtime::TickSets;

// The words every block opens with, and the first one a property names itself.
constexpr std::size_t kLive = lyra::support::kLiveEvaluationsWord;
constexpr std::size_t kBegins = lyra::support::kBegunEvaluationsWord;
constexpr std::size_t kOwn = lyra::support::kFixedEvaluationWords;

constexpr std::uint64_t kNone = lyra::support::kNoEvaluation;

// The words of a block of a table whose property names `own` of them.
auto WordsOf(EvaluationTable& table, std::uint64_t block, std::size_t own = 0)
    -> std::span<std::uint64_t> {
  return {table.Block(block), kOwn + own};
}

auto LiveRows(EvaluationTable& table, std::uint64_t blocks) -> int {
  int rows = 0;
  for (std::uint64_t block = 0; block < blocks; ++block) {
    rows += std::popcount(WordsOf(table, block)[kLive]);
  }
  return rows;
}

// Evaluations a property of one word begins, each told apart from the rest by
// waiting in a queue since a tick of its own, `ticks` of them.
auto BeginApart(EvaluationTable& table, int ticks) -> std::uint64_t {
  constexpr std::uint64_t kLongerThanAnyTest = 1U << 20U;
  std::uint64_t blocks = 0;
  for (int tick = 0; tick < ticks; ++tick) {
    blocks = table.BeginTick(1);
    for (std::uint64_t block = 0; block < blocks; ++block) {
      EXPECT_EQ(
          table.Release(block, 0, kLongerThanAnyTest, kLongerThanAnyTest), 0U);
      table.Wait(block, 0, WordsOf(table, block)[kBegins], 0);
    }
  }
  return blocks;
}

void EndAll(EvaluationTable& table) {
  for (std::uint64_t block = 0; block < table.Blocks(); ++block) {
    table.Settle(block, WordsOf(table, block)[kLive]);
  }
}

// How many evaluations leave as `rows` of a block do.
auto SettleCounted(
    EvaluationTable& table, std::uint64_t block, std::uint64_t rows)
    -> std::uint64_t {
  const std::uint64_t evaluations = table.Evaluations(block, rows);
  table.Settle(block, rows);
  return evaluations;
}

// Those standing for a tick to come are none that begin until told to, however
// many ticks pass, and each keeps the row it was given.
TEST(EvaluationTable, OnesThatStandBeginAtTheTickTheyAreToldTo) {
  EvaluationTable table;
  table.Install(kOwn + 1, 0, 0);
  table.KeepValues();
  std::set<std::uint64_t> rows;
  for (int each = 0; each < 100; ++each) rows.insert(table.Stand(kOwn));
  EXPECT_EQ(rows.size(), 100U);
  const auto in_word = [&](std::size_t word) {
    std::set<std::uint64_t> found;
    for (std::uint64_t block = 0; block < table.Blocks(); ++block) {
      for (std::uint64_t left = WordsOf(table, block, 1)[word]; left != 0;
           left &= left - 1) {
        found.insert(lyra::runtime::EvaluationRowNumber(block, left));
      }
    }
    return found;
  };
  table.BeginTick(0);
  EXPECT_EQ(in_word(kOwn), rows);
  EXPECT_TRUE(in_word(kBegins).empty());
  table.BeginTick(0);
  table.BeginStanding(kOwn);
  EXPECT_TRUE(in_word(kOwn).empty());
  EXPECT_EQ(in_word(kBegins), rows);
  EXPECT_EQ(table.NextBegun(), kNone);
  const std::uint64_t later = table.Stand(kOwn);
  EXPECT_FALSE(rows.contains(later));
  table.BeginTick(0);
  EXPECT_TRUE(in_word(kBegins).empty());
  EXPECT_EQ(in_word(kOwn), std::set{later});
}

// Without values two that stand for the same are one row, so however long
// nothing ticks the rows stay few.
TEST(EvaluationTable, OnesThatStandAlikeShareARow) {
  EvaluationTable table;
  table.Install(kOwn + 1, 0, 0);
  for (int each = 0; each < 1000; ++each) table.Stand(kOwn);
  EXPECT_LE(table.Blocks(), 2U);
  table.BeginTick(0);
  table.BeginStanding(kOwn);
  std::uint64_t begun = 0;
  for (std::uint64_t block = 0; block < table.Blocks(); ++block) {
    const std::uint64_t rows = WordsOf(table, block, 1)[kBegins];
    begun += SettleCounted(table, block, rows);
  }
  EXPECT_EQ(begun, 1000U);
}

TEST(EvaluationTable, BeginsEachEvaluationInARowOfItsOwn) {
  EvaluationTable table;
  table.Install(kOwn, 1, 0);
  EXPECT_EQ(LiveRows(table, BeginApart(table, 64)), 64);
  EXPECT_EQ(LiveRows(table, BeginApart(table, 1)), 65);
}

TEST(EvaluationTable, ATickBeginningNoneHasNoRowThatBegins) {
  EvaluationTable table;
  table.Install(kOwn, 1, 0);
  BeginApart(table, 3);
  const std::uint64_t blocks = table.BeginTick(0);
  EXPECT_EQ(LiveRows(table, blocks), 3);
  for (std::uint64_t block = 0; block < blocks; ++block) {
    EXPECT_EQ(WordsOf(table, block)[kBegins], 0U);
  }
}

TEST(EvaluationTable, EvaluationsStandingAlikeShareARowAndAreEachCounted) {
  EvaluationTable table;
  table.Install(kOwn + 1, 0, 0);
  std::uint64_t blocks = 0;
  for (int tick = 0; tick < 1000; ++tick) {
    blocks = table.BeginTick(1);
    for (std::uint64_t block = 0; block < blocks; ++block) {
      const auto words = WordsOf(table, block, 1);
      words[kOwn] |= words[kBegins];
    }
  }
  EXPECT_LE(blocks, 2U);
  std::uint64_t settled = 0;
  for (std::uint64_t block = 0; block < blocks; ++block) {
    const std::uint64_t all = WordsOf(table, block)[kLive];
    settled += SettleCounted(table, block, all);
  }
  EXPECT_EQ(settled, 1000U);
  EXPECT_EQ(LiveRows(table, blocks), 0);
}

TEST(EvaluationTable, RowsWithValuesShareOnlyWhereToldTo) {
  EvaluationTable table;
  table.Install(kOwn + 1, 0, 0);
  table.KeepValues();
  const auto begin_alike = [&] {
    const std::uint64_t blocks = table.BeginTick(1);
    for (std::uint64_t block = 0; block < blocks; ++block) {
      const auto words = WordsOf(table, block, 1);
      words[kOwn] |= words[kBegins];
    }
    return blocks;
  };
  for (int tick = 0; tick < 63; ++tick) begin_alike();
  EXPECT_FALSE(table.LacksRoom());
  EXPECT_EQ(LiveRows(table, begin_alike()), 64);
  EXPECT_TRUE(table.LacksRoom());

  // Only the rows after the one asked about, so that each two are met once. The
  // one that began last still stands as beginning.
  const std::uint64_t earlier = ~WordsOf(table, 0)[kBegins];
  EXPECT_EQ(table.StandingAs(0, 0b1), earlier & ~std::uint64_t{0b1});
  EXPECT_EQ(table.StandingAs(0, 0b100), earlier & ~std::uint64_t{0b111});
  WordsOf(table, 0, 1)[kOwn] &= ~std::uint64_t{0b10};
  EXPECT_EQ(table.StandingAs(0, 0b1), earlier & ~std::uint64_t{0b11});

  for (std::uint64_t row = 2; row < 22; ++row) {
    table.Share(0, 0b1, std::uint64_t{1} << row);
  }
  table.MakeRoom();
  const std::uint64_t blocks = begin_alike();
  EXPECT_EQ(blocks, 1U);
  EXPECT_EQ(LiveRows(table, blocks), 45);
  EXPECT_EQ(SettleCounted(table, 0, 0b1), 21U);
  EXPECT_EQ(SettleCounted(table, 0, 0b10), 1U);
}

TEST(EvaluationTable, RowsWithValuesThatStayApartAreGivenMoreRoom) {
  EvaluationTable table;
  table.Install(kOwn, 1, 0);
  table.KeepValues();
  BeginApart(table, 64);
  EXPECT_TRUE(table.LacksRoom());
  table.MakeRoom();
  EXPECT_FALSE(table.LacksRoom());
  EXPECT_EQ(LiveRows(table, table.BeginTick(1)), 65);
}

TEST(EvaluationTable, RowsAreNumberedThroughEveryBlock) {
  EXPECT_EQ(lyra::runtime::EvaluationRowNumber(0, 0b1), 0U);
  EXPECT_EQ(lyra::runtime::EvaluationRowNumber(0, 0b100), 2U);
  EXPECT_EQ(lyra::runtime::EvaluationRowNumber(2, 0b10), 129U);
}

// A row that stood for several stands for one once it is another's.
TEST(EvaluationTable, ARowTakenAgainStandsForOne) {
  EvaluationTable table;
  table.Install(kOwn, 0, 0);
  table.BeginTick(1);
  table.Stand(kBegins);
  table.Share(0, 0b01, 0b10);
  EXPECT_EQ(table.Evaluations(0, 0b01), 2U);
  table.BeginTick(1);
  EXPECT_EQ(table.Evaluations(0, 0b101), 3U);
  table.Settle(0, 0b101);
  EXPECT_EQ(WordsOf(table, 0)[kLive], 0U);
  table.BeginTick(1);
  table.BeginTick(1);
  EXPECT_EQ(WordsOf(table, 0)[kLive] & 0b01, 0b01U);
  EXPECT_EQ(table.Evaluations(0, WordsOf(table, 0)[kLive]), 2U);
}

TEST(EvaluationTable, OnesThatEndLeaveNothingForAnEvaluationToMeet) {
  EvaluationTable table;
  table.Install(kOwn + 1, 1, 0);
  BeginApart(table, 70);
  WordsOf(table, 0, 1)[kOwn] = ~std::uint64_t{0};
  EndAll(table);
  const std::uint64_t blocks = table.BeginTick(1);
  EXPECT_EQ(LiveRows(table, blocks), 1);
  for (std::uint64_t block = 0; block < blocks; ++block) {
    EXPECT_EQ(WordsOf(table, block, 1)[kOwn], 0U);
    EXPECT_EQ(table.Waiting(block, 0), 0U);
    EXPECT_EQ(table.Release(block, 0, 1, 1), 0U);
  }
}

// What a queue counts comes while no evaluation waits in it, so it is not told,
// and one that has left waited there since the time before.
TEST(EvaluationTable, OneThatHasSeenItOnceIsNotHeldBackByOneThatLeft) {
  EvaluationTable table;
  table.Install(kOwn, 1, 0);
  table.BeginTick(1);
  const std::uint64_t left = WordsOf(table, 0)[kBegins];
  table.Wait(0, 0, left, 0);
  table.Settle(0, left);
  EXPECT_EQ(table.Waiting(0, 0), 0U);
  table.BeginTick(1);
  const std::uint64_t begun = WordsOf(table, 0)[kBegins];
  table.Wait(0, 0, begun, 1);
  table.BeginTick(0);
  EXPECT_EQ(table.Release(0, 0, 2, 2), begun);
}

TEST(EvaluationTable, EveryAskerOfATickAsksOneEvaluation) {
  EvaluationTable table;
  table.Install(kOwn, 1, 1);
  EvaluationTable& inner = *table.Inner(0);
  inner.Install(kOwn + 1, 0, 0);
  BeginApart(table, 3);
  table.BeginTick(0);
  inner.Ask(&table, 0, 0, kBegins);
  EXPECT_EQ(inner.NextBegun(), kNone);
  inner.Ask(&table, 0, 0b001, kBegins);
  EXPECT_EQ(inner.NextBegun(), 0U);
  inner.Ask(&table, 0, 0b010, kBegins);
  EXPECT_EQ(inner.NextBegun(), kNone);
  ASSERT_EQ(inner.Blocks(), 1U);
  EXPECT_EQ(LiveRows(inner, 1), 1);
  EXPECT_EQ(inner.Askers(0, kBegins), 0b011U);
  WordsOf(inner, 0, 1)[kOwn] = WordsOf(inner, 0)[kBegins];
  EXPECT_EQ(inner.Askers(0, kOwn), 0b011U);

  table.BeginTick(0);
  inner.Ask(&table, 0, 0b110, kBegins);
  EXPECT_EQ(LiveRows(inner, 1), 2);
  EXPECT_EQ(inner.Askers(0, kBegins), 0b110U);
  EXPECT_EQ(inner.Askers(0, kOwn), 0b011U);

  const std::uint64_t begun = WordsOf(inner, 0)[kBegins];
  const std::uint64_t before = WordsOf(inner, 0)[kLive] & ~begun;
  EXPECT_EQ(inner.Asked(0, 0b001, 0), before);
  EXPECT_EQ(inner.Asked(0, 0b010, 0), before | begun);
  EXPECT_EQ(inner.Asked(0, 0b100, 0), begun);
  EXPECT_EQ(inner.Asked(0, 0b1000, 0), 0U);
}

TEST(EvaluationTable, AWaitWithNoLastTickCanBeOverAtEveryOneFromItsFirst) {
  EvaluationTable table;
  table.Install(kOwn, 1, 0);
  constexpr std::uint64_t kNoLast = lyra::support::kNoLastTick;
  table.BeginTick(1);
  const std::uint64_t row = WordsOf(table, 0)[kBegins];
  table.Wait(0, 0, row, 0);
  table.BeginTick(0);
  EXPECT_EQ(table.Release(0, 0, 4, kNoLast), 0U);
  TickSets sets;
  const std::uint64_t remaining = table.Remaining(&sets, 0, 0, row, 4, kNoLast);
  EXPECT_FALSE(sets.ShareAny(remaining, sets.Between(0, 2)));
  EXPECT_TRUE(sets.ShareAny(remaining, sets.Between(3, 3)));
  EXPECT_TRUE(sets.ShareAny(remaining, sets.Between(1000, 1000)));
}

TEST(EvaluationTable, AnAnsweredInnerEvaluationStaysUntilTheNextTick) {
  EvaluationTable table;
  table.Install(kOwn, 1, 1);
  EvaluationTable& inner = *table.Inner(0);
  inner.Install(kOwn, 0, 0);
  BeginApart(table, 1);
  table.BeginTick(0);
  inner.Ask(&table, 0, 1, kBegins);
  inner.Answer(0, WordsOf(inner, 0)[kLive]);
  EXPECT_EQ(inner.Askers(0, kLive), 1U);
  table.BeginTick(0);
  EXPECT_EQ(LiveRows(inner, inner.Blocks()), 0);
  EXPECT_EQ(inner.Askers(0, kLive), 0U);
}

// Every row of a block holds an evaluation as one more is asked for: those
// there stay in their rows until the tick is over, and share one after.
TEST(EvaluationTable, RowsAreSharedOnlyFromOneTickToTheNext) {
  EvaluationTable table;
  table.Install(kOwn, 1, 1);
  EvaluationTable& inner = *table.Inner(0);
  inner.Install(kOwn + 1, 0, 0);
  BeginApart(table, 1);
  for (int tick = 0; tick < 63; ++tick) {
    table.BeginTick(0);
    inner.Ask(&table, 0, 1, kBegins);
  }
  table.BeginTick(0);
  inner.Ask(&table, 0, 1, kBegins);
  ASSERT_EQ(inner.Blocks(), 1U);
  inner.Ask(&table, 0, 1, kOwn);
  EXPECT_EQ(inner.Blocks(), 2U);
  EXPECT_EQ(LiveRows(inner, 1), 64);
  EXPECT_EQ(LiveRows(inner, 2), 65);
  inner.Answer(1, 1);
  table.BeginTick(0);
  EXPECT_EQ(LiveRows(inner, inner.Blocks()), 64);
  for (int tick = 0; tick < 64; ++tick) {
    table.BeginTick(0);
    inner.Ask(&table, 0, 1, kBegins);
  }
  table.BeginTick(0);
  EXPECT_LE(LiveRows(inner, inner.Blocks()), 4);
  EXPECT_EQ(inner.Askers(0, kLive), 1U);
}

// The attempts a list runs for come to it themselves and through evaluations
// they ask for, some of them both ways and some only after it has run.
TEST(EvaluationTable, AListRunsOnceForEachAttemptThatComesToIt) {
  EvaluationTable table;
  table.Install(kOwn, 1, 3);
  EvaluationTable& outer = *table.Inner(0);
  outer.Install(kOwn, 0, 1);
  EvaluationTable& inner = *outer.Inner(0);
  inner.Install(kOwn, 0, 0);
  EvaluationTable& other = *table.Inner(1);
  other.Install(kOwn + 1, 0, 0);
  EvaluationTable& list = *table.Inner(2);
  list.Install(kOwn, 0, 0);
  BeginApart(table, 5);
  // The last row stands for seven attempts.
  table.BeginTick(7);

  outer.Ask(&table, 0, 0b000011, kBegins);
  inner.Ask(&outer, 0, 1, kBegins);
  other.Ask(&table, 0, 0b000110, kBegins);
  const std::uint64_t run = list.Begin(&inner, 0, 0, kBegins);
  EXPECT_EQ(run, 0U);
  EXPECT_EQ(list.AttemptsYetToRun(0, 1), 0U);
  list.RunFor(&inner, 0, 1, run);
  EXPECT_EQ(list.AttemptsYetToRun(0, 1), 2U);
  EXPECT_EQ(list.AttemptsYetToRun(0, 1), 0U);
  list.RunFor(&other, 0, 1, run);
  EXPECT_EQ(list.AttemptsYetToRun(0, 1), 1U);
  list.RunFor(&table, 0, 0b100001, run);
  EXPECT_EQ(list.AttemptsYetToRun(0, 1), 7U);

  outer.Ask(&table, 0, 0b001000, kBegins);
  EXPECT_EQ(list.AttemptsYetToRun(0, 1), 1U);

  // What has left asks for nobody any more, whoever has its row after.
  const std::uint64_t alone = list.Begin(&other, 0, 0, kBegins);
  other.Ask(&table, 0, 0b010000, kOwn);
  list.RunFor(&other, 0, 0b10, alone);
  other.Forget(0, 0b010000);
  EXPECT_EQ(list.AttemptsYetToRun(0, 0b10), 0U);

  // Another tick runs it anew.
  table.BeginTick(0);
  const std::uint64_t again = list.Begin(&table, 0, 0, kBegins);
  list.RunFor(&table, 0, 0b000011, again);
  EXPECT_EQ(
      list.AttemptsYetToRun(again / 64, std::uint64_t{1} << (again % 64)), 2U);
}

// Two values are asked with from one place, and the evaluation given each goes
// on from another place, at the tick it began at and at a later one.
TEST(EvaluationTable, ThoseAskingForOneThatGoesOnAskForWhatItGoesOnAs) {
  EvaluationTable table;
  table.Install(kOwn, 1, 1);
  EvaluationTable& inner = *table.Inner(0);
  constexpr std::uint64_t kFrom = kOwn;
  constexpr std::uint64_t kOnto = kOwn + 1;
  inner.Install(kOwn + 2, 0, 0);
  inner.KeepValues();
  BeginApart(table, 3);
  table.BeginTick(0);
  const auto row = [](std::uint64_t evaluation) {
    return std::uint64_t{1} << evaluation;
  };

  const std::uint64_t first = inner.Begin(&table, 0, 0b001, kFrom);
  EXPECT_EQ(inner.BegunFor(&table, 0, 0b010, kFrom, kNone), first);
  EXPECT_EQ(inner.BegunFor(&table, 0, 0b010, kOnto, kNone), kNone);
  EXPECT_EQ(inner.BegunFor(&table, 0, 0b010, kFrom, first), kNone);
  const std::uint64_t second = inner.Begin(&table, 0, 0b010, kFrom);
  EXPECT_EQ(inner.BegunFor(&table, 0, 0b010, kFrom, first), second);
  EXPECT_EQ(inner.NextBegun(), first);
  EXPECT_EQ(inner.NextBegun(), second);
  EXPECT_EQ(inner.NextBegun(), kNone);

  // It went on, so another row has to ask anew, and one it went on for does
  // not.
  const std::uint64_t onward = inner.Begin(&inner, 0, row(first), kOnto);
  EXPECT_EQ(WordsOf(inner, 0, 2)[kFrom], row(first) | row(second));
  EXPECT_EQ(WordsOf(inner, 0, 2)[kOnto], row(onward));
  EXPECT_EQ(inner.NextBegun(), onward);
  EXPECT_EQ(inner.Asked(0, 0b001, 0), row(first) | row(onward));
  EXPECT_EQ(inner.BegunFor(&table, 0, 0b001, kFrom, kNone), first);
  EXPECT_EQ(inner.BegunFor(&table, 0, 0b100, kFrom, kNone), second);

  // The second goes on with the same values, and so as the same evaluation.
  EXPECT_EQ(inner.BegunFor(&inner, 0, row(second), kOnto, kNone), onward);
  inner.Join(&inner, 0, row(second), onward);
  EXPECT_EQ(inner.NextBegun(), kNone);
  EXPECT_EQ(inner.Asked(0, 0b010, 0), row(second) | row(onward));
  inner.Answer(0, row(first) | row(second));

  table.BeginTick(0);
  EXPECT_EQ(WordsOf(inner, 0, 2)[kFrom] | WordsOf(inner, 0, 2)[kOnto], 0U);
  EXPECT_EQ(inner.BegunFor(&inner, 0, row(onward), kOnto, kNone), kNone);
  const std::uint64_t later = inner.Begin(&inner, 0, row(onward), kOnto);
  EXPECT_NE(later, onward);
  inner.Answer(0, row(onward));
  table.BeginTick(0);
  EXPECT_EQ(LiveRows(inner, 1), 1);
  EXPECT_EQ(inner.Askers(0, kLive), 0b011U);
}

TEST(EvaluationTable, ThereIsRoomForAsManyAsBeganAtTheLastTick) {
  EvaluationTable table;
  table.Install(kOwn, 1, 1);
  EvaluationTable& inner = *table.Inner(0);
  inner.Install(kOwn, 0, 0);
  inner.KeepValues();
  BeginApart(table, 1);
  table.BeginTick(0);
  std::set<std::uint64_t> begun;
  for (int one = 0; one < 40; ++one) {
    begun.insert(inner.Begin(&table, 0, 1, kBegins));
  }
  EXPECT_EQ(begun.size(), 40U);
  EXPECT_TRUE(inner.LacksRoom());
  inner.MakeRoom();
  EXPECT_FALSE(inner.LacksRoom());
  EXPECT_EQ(inner.Blocks(), 2U);
}

TEST(EvaluationTable, AnEvaluationNothingAsksAnyMoreLeavesWithAllItAsks) {
  EvaluationTable table;
  table.Install(kOwn, 1, 1);
  EvaluationTable& inner = *table.Inner(0);
  inner.Install(kOwn, 0, 1);
  EvaluationTable& innermost = *inner.Inner(0);
  innermost.Install(kOwn, 0, 0);
  BeginApart(table, 2);
  table.BeginTick(0);
  inner.Ask(&table, 0, 0b11, kBegins);
  innermost.Ask(&inner, 0, WordsOf(inner, 0)[kBegins], kBegins);
  inner.Forget(0, 0b01);
  EXPECT_EQ(LiveRows(inner, 1), 1);
  EXPECT_EQ(LiveRows(innermost, 1), 1);
  table.Settle(0, 0b10);
  EXPECT_EQ(LiveRows(inner, 1), 0);
  EXPECT_EQ(LiveRows(innermost, 1), 0);
}

// As where everyone asking for one has an answer at the tick it begins at, and
// another asks for the same after.
TEST(EvaluationTable, OneEveryoneHasLeftIsNotAskedForAgain) {
  EvaluationTable table;
  table.Install(kOwn, 0, 1);
  EvaluationTable& inner = *table.Inner(0);
  inner.Install(kOwn, 0, 0);
  table.BeginTick(1);
  inner.Ask(&table, 0, 0b01, kBegins);
  const std::uint64_t left = inner.NextBegun();
  inner.Forget(0, 0b01);
  inner.Ask(&table, 0, 0b10, kBegins);
  const std::uint64_t begun = inner.NextBegun();
  ASSERT_NE(begun, kNone);
  EXPECT_NE(begun, left);
  EXPECT_EQ(LiveRows(inner, 1), 1);
  EXPECT_EQ(inner.Askers(0, kLive), 0b10U);
}

// Each outer evaluation asks one more at every tick, as `always` does, and each
// inner one waits two ticks, so the outer ones come to ask the same.
TEST(EvaluationTable, EvaluationsShareARowOnlyWhereTheyAskTheSame) {
  EvaluationTable table;
  table.Install(kOwn, 0, 1);
  EvaluationTable& inner = *table.Inner(0);
  inner.Install(kOwn, 1, 0);
  std::uint64_t blocks = 0;
  for (int tick = 0; tick < 1000; ++tick) {
    blocks = table.BeginTick(1);
    for (std::uint64_t block = 0; block < blocks; ++block) {
      inner.Ask(&table, block, WordsOf(table, block)[kLive], kBegins);
    }
    for (std::uint64_t block = 0; block < inner.Blocks(); ++block) {
      inner.Answer(block, inner.Release(block, 0, 2, 2));
      inner.Wait(block, 0, WordsOf(inner, block)[kBegins], 0);
    }
  }
  EXPECT_LE(blocks, 2U);
  std::uint64_t evaluations = 0;
  for (std::uint64_t block = 0; block < blocks; ++block) {
    const std::uint64_t all = WordsOf(table, block)[kLive];
    EXPECT_EQ(inner.Askers(block, kBegins), all);
    evaluations += SettleCounted(table, block, all);
  }
  EXPECT_EQ(evaluations, 1000U);
  EXPECT_EQ(LiveRows(inner, inner.Blocks()), 0);
}

// Evaluations needing one another, against the definition: what one comes to is
// its own part and what each it needs comes to, whenever each of those is told.
// Every one asked for has its answer at the first tick that tells it, what has
// nothing left to say of its own leaves, and at every tick each says what it
// would come to if the run ended there.
TEST(EvaluationTable, OneAnswersAsSoonAsWhatItNeedsTellsIt) {
  constexpr std::uint64_t kPlaces = 2;
  constexpr std::uint64_t kHolds = kOwn + kPlaces;
  constexpr std::uint64_t kFails = kHolds + 1;
  constexpr std::uint64_t kWaits = kHolds + 2;
  constexpr std::uint64_t kWouldHold = kHolds + 3;
  constexpr std::uint64_t kWouldFail = kHolds + 4;
  constexpr std::uint64_t kWords = kOwn + kPlaces + 5;
  constexpr int kTicks = 60;
  // A part of its own is told at most this many ticks after it began.
  constexpr int kLongest = 6;
  enum class Told { kOpen, kHolds, kFails };
  struct Evaluation {
    bool own = false;
    int at = 0;
    // What its own part comes to where the run ends before that is told.
    bool own_at_end = false;
    struct Need {
      std::size_t of;
      bool holds;
    };
    std::vector<Need> needs;
    Told told = Told::kOpen;
  };
  std::size_t most = 0;
  for (std::uint32_t seed = 0; seed < 1000; ++seed) {
    std::mt19937 random(seed);
    const auto one_in = [&](unsigned n) { return random() % n == 0; };
    EvaluationTable table;
    table.Install(kOwn + 1, 1, 1);
    EvaluationTable& inner = *table.Inner(0);
    inner.Install(kWords, 0, 0);
    std::vector<Evaluation> all;
    // The two of each tick, the one of the place 0 being asked for around.
    const auto number_of = [](int tick, std::uint64_t place) {
      return (static_cast<std::size_t>(tick) * kPlaces) + place;
    };
    const std::array<bool, 3> signs{one_in(2), one_in(2), one_in(2)};
    const bool both = one_in(2);
    std::map<std::uint64_t, std::size_t> at_row;
    std::vector<Told> answered(static_cast<std::size_t>(kTicks), Told::kOpen);
    // What each has come to by the tick `now`, those it needs being after it.
    const auto work_out = [&](int now) {
      for (std::size_t at = all.size(); at-- > 0;) {
        Evaluation& one = all[at];
        if (one.told != Told::kOpen) continue;
        const bool needs_more = at / kPlaces == static_cast<std::size_t>(now) &&
                                (at % kPlaces == 1 || both);
        // One that needs another of the next tick cannot hold before that.
        bool holds = one.at <= now && one.own && !needs_more;
        bool fails = one.at <= now && !one.own;
        for (const auto& need : one.needs) {
          const Told told = all[need.of].told;
          const bool met = (told == Told::kHolds) == need.holds;
          fails = fails || (told != Told::kOpen && !met);
          holds = holds && told != Told::kOpen && met;
        }
        if (fails) one.told = Told::kFails;
        if (holds && !fails) one.told = Told::kHolds;
      }
    };
    for (int now = 0; now < kTicks; ++now) {
      table.BeginTick(1);
      std::map<std::uint64_t, std::size_t> before = at_row;
      std::erase_if(before, [&](const auto& row) {
        const std::uint64_t live = WordsOf(inner, row.first / 64)[kLive];
        return (live >> (row.first % 64) & 1U) == 0;
      });
      // Begins the two of the tick, each with a part of its own.
      for (std::uint64_t place = 0; place < kPlaces; ++place) {
        all.push_back(
            Evaluation{
                .own = !one_in(4),
                .at = now + static_cast<int>(random() % kLongest),
                .own_at_end = one_in(2),
                .needs = {},
                .told = Told::kOpen});
      }
      at_row = before;
      const auto begun = [&](std::uint64_t place) {
        return inner.BegunFor(&table, 0, 0, kOwn + place, kNone);
      };
      const auto need = [&](std::uint64_t row, std::size_t from,
                            std::uint64_t place, std::size_t kind) {
        inner.NeedFrom(
            row / 64, std::uint64_t{1} << (row % 64), kOwn + place,
            signs.at(kind));
        const std::size_t of = number_of(now, place);
        all[from].needs.push_back({.of = of, .holds = signs.at(kind)});
        at_row[begun(place)] = of;
      };
      for (const auto& [row, from] : before) {
        if (from / kPlaces != static_cast<std::size_t>(now) - 1) continue;
        if (from % kPlaces == 1) need(row, from, 0, 0);
        if (from % kPlaces == 0 && both) need(row, from, 1, 1);
      }
      // The attempt beginning asks for the one of the place 0.
      const std::uint64_t attempt = WordsOf(table, 0)[kBegins];
      ASSERT_NE(attempt, 0U);
      inner.Ask(&table, 0, attempt, kOwn);
      at_row[begun(0)] = number_of(now, 0);
      need(begun(0), number_of(now, 0), 1, 2);
      for (const auto& [row, of] : at_row) {
        const std::uint64_t bit = std::uint64_t{1} << (row % 64);
        const auto words = WordsOf(inner, row / 64, kWords - kOwn);
        words[kHolds] &= ~bit;
        words[kFails] &= ~bit;
        // What it needs of the next tick is its own part until that comes.
        const bool next = of / kPlaces == static_cast<std::size_t>(now);
        const bool waits_for_next = next && (of % kPlaces == 1 || both);
        if (all[of].at <= now && !all[of].own) words[kFails] |= bit;
        if (all[of].at <= now && all[of].own && !waits_for_next) {
          words[kHolds] |= bit;
        }
        words[kWouldHold] &= ~bit;
        words[kWouldFail] &= ~bit;
        // Only a part that still waits has yet to say what it would come to.
        if (all[of].at > now || (all[of].own && waits_for_next)) {
          words[all[of].own_at_end ? kWouldHold : kWouldFail] |= bit;
        }
      }
      while (inner.NextBegun() != kNone) {
      }
      inner.Resolve(kHolds, kFails, kWaits);
      work_out(now);
      inner.ResolveAsItStands(kHolds, kWouldHold, kWouldFail);
      std::vector<bool> would(all.size());
      for (std::size_t at = all.size(); at-- > 0;) {
        const Evaluation& one = all[at];
        if (one.told != Told::kOpen) {
          would[at] = one.told == Told::kHolds;
          continue;
        }
        const bool needs_more = at / kPlaces == static_cast<std::size_t>(now) &&
                                (at % kPlaces == 1 || both);
        would[at] = (one.at <= now && !needs_more) || one.own_at_end;
        for (const auto& need : one.needs) {
          if (would[need.of] != need.holds) would[at] = false;
        }
      }
      std::size_t live = 0;
      for (std::uint64_t block = 0; block < inner.Blocks(); ++block) {
        live += static_cast<std::size_t>(
            std::popcount(WordsOf(inner, block, kWords - kOwn)[kWaits]));
      }
      // One that needs two of the next tick stands as they come to together.
      if (!both) most = std::max(most, live);
      // Whoever began at a tick has the row of that number, none sharing.
      for (int of = 0; of <= now; ++of) {
        const auto asker = static_cast<std::size_t>(of);
        if (answered[asker] != Told::kOpen) continue;
        const std::uint64_t row = std::uint64_t{1} << of;
        const bool fails = (inner.Askers(0, kFails) & row) != 0;
        const bool open = (inner.Askers(0, kWaits) & row) != 0;
        if (fails) answered[asker] = Told::kFails;
        if (!fails && !open) answered[asker] = Told::kHolds;
        const Evaluation& asked_for = all[number_of(of, 0)];
        ASSERT_EQ(answered[asker], asked_for.told)
            << "seed " << seed << " tick " << now << " of " << of;
        ASSERT_EQ(
            (inner.Askers(0, kWouldFail) & row) == 0, would[number_of(of, 0)])
            << "ending: seed " << seed << " tick " << now << " of " << of;
        if (answered[asker] == Told::kFails) inner.Forget(0, row);
      }
      // Everyone waits, so that none leaves its row or shares it.
      table.Wait(0, 0, std::uint64_t{1} << now, 0);
    }
  }
  EXPECT_LE(most, std::size_t{4} * kLongest);
}

// A property that holds where a part of its own does and it does again at the
// next tick, the part never being told: those begun at different ticks come to
// stand alike.
TEST(EvaluationTable, OnesThatNeedTheNextToHoldComeToStandAlike) {
  constexpr std::uint64_t kHolds = kOwn + 1;
  constexpr std::uint64_t kFails = kOwn + 2;
  constexpr std::uint64_t kWaits = kOwn + 3;
  EvaluationTable table;
  table.Install(kOwn, 0, 1);
  EvaluationTable& inner = *table.Inner(0);
  inner.Install(kOwn + 4, 0, 0);
  std::uint64_t blocks = 0;
  std::vector<std::uint64_t> last;
  for (int tick = 0; tick < 2000; ++tick) {
    last.assign(inner.Blocks(), 0);
    for (std::uint64_t block = 0; block < inner.Blocks(); ++block) {
      last[block] = WordsOf(inner, block)[kBegins];
    }
    blocks = table.BeginTick(1);
    for (std::uint64_t block = 0; block < last.size(); ++block) {
      inner.NeedFrom(
          block, last[block] & WordsOf(inner, block)[kLive], kOwn, true);
    }
    for (std::uint64_t block = 0; block < blocks; ++block) {
      inner.Ask(&table, block, WordsOf(table, block)[kBegins], kOwn);
    }
    while (inner.NextBegun() != kNone) {
    }
    inner.Resolve(kHolds, kFails, kWaits);
  }
  EXPECT_LE(LiveRows(table, blocks), 128);
  EXPECT_LE(LiveRows(inner, inner.Blocks()), 128);

  // The part of the ones begun last fails, and with them all that asked.
  blocks = table.BeginTick(0);
  for (std::uint64_t block = 0; block < inner.Blocks(); ++block) {
    WordsOf(inner, block, 4)[kFails] = WordsOf(inner, block)[kLive];
  }
  inner.Resolve(kHolds, kFails, kWaits);
  std::uint64_t settled = 0;
  for (std::uint64_t block = 0; block < blocks; ++block) {
    const std::uint64_t failed = inner.Askers(block, kFails);
    settled += SettleCounted(table, block, failed);
  }
  EXPECT_EQ(settled, 2000U);
}

// `p until q` where p begins one that goes on and q one that fails, so that no
// attempt has an answer: a part that needs q to fail, which needs p to, which
// needs the q of the next tick to fail in turn. They come to stand alike.
TEST(EvaluationTable, OnesThatWaitOnTheNextComeToStandAlike) {
  constexpr std::uint64_t kUntil = kOwn;
  constexpr std::uint64_t kNotQ = kOwn + 1;
  constexpr std::uint64_t kP = kOwn + 2;
  constexpr std::uint64_t kHolds = kOwn + 3;
  constexpr std::uint64_t kFails = kOwn + 4;
  constexpr std::uint64_t kWaits = kOwn + 5;
  constexpr std::size_t kWords = 6;
  EvaluationTable table;
  table.Install(kOwn, 0, 1);
  EvaluationTable& inner = *table.Inner(0);
  inner.Install(kOwn + kWords, 0, 0);
  const auto need = [&](std::uint64_t block, std::uint64_t rows,
                        std::uint64_t place) {
    inner.NeedFrom(block, rows, place, false);
  };
  std::uint64_t blocks = 0;
  for (int tick = 0; tick < 2000; ++tick) {
    std::vector<std::uint64_t> last;
    for (std::uint64_t block = 0; block < inner.Blocks(); ++block) {
      last.push_back(WordsOf(inner, block, kWords)[kP]);
    }
    blocks = table.BeginTick(1);
    for (std::uint64_t block = 0; block < last.size(); ++block) {
      const auto words = WordsOf(inner, block, kWords);
      need(block, last[block] & words[kLive], kNotQ);
      words[kHolds] |= last[block] & words[kLive];
    }
    for (std::uint64_t block = 0; block < blocks; ++block) {
      inner.Ask(&table, block, WordsOf(table, block)[kBegins], kUntil);
    }
    for (std::uint64_t one = inner.NextBegun(); one != kNone;
         one = inner.NextBegun()) {
      const std::uint64_t row = std::uint64_t{1} << (one % 64);
      const auto begins = [&](std::uint64_t place) {
        return (WordsOf(inner, one / 64, kWords)[place] & row) != 0;
      };
      if (begins(kUntil)) need(one / 64, row, kNotQ);
      if (begins(kNotQ)) need(one / 64, row, kP);
      if (!begins(kP)) WordsOf(inner, one / 64, kWords)[kHolds] |= row;
    }
    inner.Resolve(kHolds, kFails, kWaits);
  }
  EXPECT_LE(LiveRows(table, blocks), 128);
  EXPECT_LE(LiveRows(inner, inner.Blocks()), 192);

  // The p of the last tick fails, and with it all that asked.
  std::vector<std::uint64_t> last;
  for (std::uint64_t block = 0; block < inner.Blocks(); ++block) {
    last.push_back(WordsOf(inner, block, kWords)[kP]);
  }
  blocks = table.BeginTick(0);
  for (std::uint64_t block = 0; block < last.size(); ++block) {
    const auto words = WordsOf(inner, block, kWords);
    words[kFails] = last[block] & words[kLive];
  }
  inner.Resolve(kHolds, kFails, kWaits);
  std::uint64_t settled = 0;
  for (std::uint64_t block = 0; block < blocks; ++block) {
    const std::uint64_t failed = inner.Askers(block, kFails);
    settled += SettleCounted(table, block, failed);
  }
  EXPECT_EQ(settled, 2000U);
}

// A property that holds where another one does or it does again at the next
// tick, the other never being told. That is where no evaluation holds that
// needs both to fail, so each tick begins one that is needed to fail by the
// property's own and to hold by the one before it. They come to stand alike,
// needed as they are.
TEST(EvaluationTable, OnesThatAreNeededComeToStandAlike) {
  constexpr std::uint64_t kAgain = kOwn;
  constexpr std::uint64_t kOther = kOwn + 1;
  constexpr std::uint64_t kHolds = kOwn + 2;
  constexpr std::uint64_t kFails = kOwn + 3;
  constexpr std::uint64_t kWaits = kOwn + 4;
  constexpr std::uint64_t kNextDue = kOwn + 5;
  constexpr std::uint64_t kOtherOpen = kOwn + 6;
  constexpr std::uint64_t kNeither = kOwn + 7;
  constexpr std::size_t kWords = 8;
  EvaluationTable table;
  table.Install(kOwn, 0, 1);
  EvaluationTable& inner = *table.Inner(0);
  inner.Install(kOwn + kWords, 0, 0);
  std::uint64_t blocks = 0;
  for (int tick = 0; tick < 2000; ++tick) {
    blocks = table.BeginTick(1);
    const std::uint64_t known = inner.Blocks();
    for (std::uint64_t block = 0; block < known; ++block) {
      const auto words = WordsOf(inner, block, kWords);
      const std::uint64_t due = std::exchange(words[kNextDue], 0);
      words[kHolds] |= due;
      inner.NeedFrom(block, due, kAgain, false);
    }
    for (std::uint64_t block = 0; block < blocks; ++block) {
      inner.Ask(&table, block, WordsOf(table, block)[kBegins], kAgain);
    }
    for (std::uint64_t one = inner.NextBegun(); one != kNone;
         one = inner.NextBegun()) {
      const std::uint64_t row = std::uint64_t{1} << (one % 64);
      const auto words = WordsOf(inner, one / 64, kWords);
      if ((words[kOther] & row) != 0) {
        words[kOtherOpen] |= row;
      } else if ((words[kNeither] & row) != 0) {
        words[kNextDue] |= row;
        inner.NeedFrom(one / 64, row, kOther, false);
      } else {
        words[kHolds] |= row;
        inner.NeedFrom(one / 64, row, kNeither, false);
      }
    }
    inner.Resolve(kHolds, kFails, kWaits);
  }
  EXPECT_LE(LiveRows(table, blocks), 128);
  EXPECT_LE(LiveRows(inner, inner.Blocks()), 192);

  // The other holds, and with it all that asked.
  blocks = table.BeginTick(0);
  for (std::uint64_t block = 0; block < inner.Blocks(); ++block) {
    const auto words = WordsOf(inner, block, kWords);
    words[kHolds] |= words[kOtherOpen] & words[kLive];
  }
  inner.Resolve(kHolds, kFails, kWaits);
  std::uint64_t settled = 0;
  for (std::uint64_t block = 0; block < blocks; ++block) {
    const std::uint64_t held = inner.Askers(block, kHolds);
    settled += SettleCounted(table, block, held);
  }
  EXPECT_EQ(settled, 2000U);
}

// A property that holds where it does again at the next tick, and where another
// one fails or it does again at that same tick. The second follows from the
// first, so what was begun for it goes and those of all ticks stand alike.
TEST(EvaluationTable, WhatFollowsFromTheRestIsNotNeeded) {
  constexpr std::uint64_t kAgain = kOwn;
  constexpr std::uint64_t kNeither = kOwn + 1;
  constexpr std::uint64_t kOther = kOwn + 2;
  constexpr std::uint64_t kHolds = kOwn + 3;
  constexpr std::uint64_t kFails = kOwn + 4;
  constexpr std::uint64_t kWaits = kOwn + 5;
  constexpr std::uint64_t kNextDue = kOwn + 6;
  constexpr std::size_t kWords = 7;
  EvaluationTable table;
  table.Install(kOwn, 0, 1);
  EvaluationTable& inner = *table.Inner(0);
  inner.Install(kOwn + kWords, 0, 0);
  std::uint64_t blocks = 0;
  for (int tick = 0; tick < 300; ++tick) {
    blocks = table.BeginTick(1);
    const std::uint64_t known = inner.Blocks();
    for (std::uint64_t block = 0; block < known; ++block) {
      const auto words = WordsOf(inner, block, kWords);
      const std::uint64_t due = std::exchange(words[kNextDue], 0);
      words[kHolds] |= due;
      inner.NeedFrom(block, due, kAgain, true);
      inner.NeedFrom(block, due, kNeither, false);
    }
    for (std::uint64_t block = 0; block < blocks; ++block) {
      inner.Ask(&table, block, WordsOf(table, block)[kBegins], kAgain);
    }
    for (std::uint64_t one = inner.NextBegun(); one != kNone;
         one = inner.NextBegun()) {
      const std::uint64_t row = std::uint64_t{1} << (one % 64);
      const auto words = WordsOf(inner, one / 64, kWords);
      if ((words[kAgain] & row) != 0) words[kNextDue] |= row;
      if ((words[kNeither] & row) != 0) {
        words[kHolds] |= row;
        inner.NeedFrom(one / 64, row, kOther, true);
        inner.NeedFrom(one / 64, row, kAgain, false);
      }
    }
    inner.Resolve(kHolds, kFails, kWaits);
    // The one of this tick, and what waited for it if anything.
    EXPECT_LE(LiveRows(inner, inner.Blocks()), 3) << "tick " << tick;
  }

  // The last of them fails, and with it all that asked.
  blocks = table.BeginTick(0);
  for (std::uint64_t block = 0; block < inner.Blocks(); ++block) {
    const auto words = WordsOf(inner, block, kWords);
    words[kFails] |= std::exchange(words[kNextDue], 0);
  }
  inner.Resolve(kHolds, kFails, kWaits);
  std::uint64_t settled = 0;
  for (std::uint64_t block = 0; block < blocks; ++block) {
    const std::uint64_t failed = inner.Askers(block, kFails);
    settled += SettleCounted(table, block, failed);
  }
  EXPECT_EQ(settled, 300U);
}

// Every operation against evaluations kept one by one. An evaluation is known
// by the tick it began at, which the model carries for each row; it waits in
// two queues and is settled, withdrawn from a queue or cleared at random.
TEST(EvaluationTable, AnswersAsEvaluationsKeptOneByOneWould) {
  constexpr std::size_t kQueues = 2;
  struct Bounds {
    std::uint64_t least;
    std::uint64_t most;
  };
  const std::vector<Bounds> bounds{
      {.least = 2, .most = 2}, {.least = 3, .most = 90}};
  constexpr std::uint64_t kLast = 90;
  TickSets sets;
  for (std::uint32_t seed = 0; seed < 8; ++seed) {
    std::mt19937 random(seed);
    const auto one_in = [&](unsigned n) { return random() % n == 0; };
    EvaluationTable table;
    // A word for each bit of the tick an evaluation began at, so no two stand
    // alike and a row says which evaluation it is.
    constexpr std::size_t kNameBits = 11;
    table.Install(kOwn + kNameBits, kQueues, 0);
    const auto name_of = [&](std::uint64_t block, int row) {
      std::uint64_t name = 0;
      for (std::size_t bit = 0; bit < kNameBits; ++bit) {
        name |= (WordsOf(table, block, kNameBits)[kOwn + bit] >> row & 1U)
                << bit;
      }
      return name;
    };
    std::set<std::uint64_t> live;
    std::vector<std::map<std::uint64_t, std::set<std::uint64_t>>> waits(
        kQueues);
    // How often what they wait for has come.
    std::uint64_t times = 0;
    for (std::uint64_t now = 1; now < (1U << kNameBits); ++now) {
      const bool begins = !one_in(5);
      const std::uint64_t blocks = table.BeginTick(begins ? 1 : 0);
      if (begins) live.insert(now);
      // It comes at this tick or not, for every one alike.
      const bool comes = !one_in(3);
      if (comes) ++times;
      std::set<std::uint64_t> seen;
      std::vector<std::set<std::uint64_t>> released(kQueues);
      for (std::uint64_t block = 0; block < blocks; ++block) {
        const auto words = WordsOf(table, block, kNameBits);
        for (std::size_t bit = 0; bit < kNameBits; ++bit) {
          if ((now >> bit & 1U) != 0) words[kOwn + bit] |= words[kBegins];
        }
        const auto names = [&](std::uint64_t rows, auto&& each) {
          for (; rows != 0; rows &= rows - 1) {
            each(name_of(block, std::countr_zero(rows)));
          }
        };
        names(words[kLive], [&](std::uint64_t name) { seen.insert(name); });
        for (std::size_t queue = 0; comes && queue < kQueues; ++queue) {
          names(
              table.Release(
                  block, queue, bounds[queue].least, bounds[queue].most),
              [&](std::uint64_t name) { released[queue].insert(name); });
        }
        if (!one_in(20)) continue;
        for (std::uint64_t left = words[kLive]; left != 0; left &= left - 1) {
          const std::uint64_t name = name_of(block, std::countr_zero(left));
          const std::uint64_t row = left & (0 - left);
          for (std::size_t queue = 0; queue < kQueues; ++queue) {
            const auto [least, most] = bounds[queue];
            std::vector<bool> ends(kLast + 1);
            for (const auto& [since, waiting] : waits[queue]) {
              if (!waiting.contains(name)) continue;
              const std::uint64_t age = times - since;
              if (age >= most) continue;
              for (std::uint64_t more = 1; age + more <= most; ++more) {
                if (age + more >= least) ends[more] = true;
              }
            }
            sets.Clear();
            const std::uint64_t remaining =
                table.Remaining(&sets, block, queue, row, least, most);
            for (std::uint64_t more = 0; more <= kLast; ++more) {
              ASSERT_EQ(
                  sets.ShareAny(remaining, sets.Between(more, more)),
                  ends[more])
                  << "seed " << seed << " tick " << now << " queue " << queue
                  << " in " << more;
            }
          }
        }
      }
      ASSERT_EQ(seen, live) << "seed " << seed << " tick " << now;
      for (std::size_t queue = 0; comes && queue < kQueues; ++queue) {
        std::set<std::uint64_t> expected;
        for (auto at = waits[queue].begin(); at != waits[queue].end();) {
          const std::uint64_t age = times - at->first;
          if (age >= bounds[queue].least) {
            for (const std::uint64_t name : at->second) {
              if (live.contains(name)) expected.insert(name);
            }
          }
          at = age >= bounds[queue].most ? waits[queue].erase(at) : ++at;
        }
        ASSERT_EQ(released[queue], expected)
            << "seed " << seed << " tick " << now << " queue " << queue;
      }
      if (one_in(300)) {
        EndAll(table);
        live.clear();
        for (auto& queue : waits) queue.clear();
        continue;
      }
      // Those that begin to wait where it comes have seen it already or not.
      const bool seen_once = comes && one_in(2);
      for (std::uint64_t block = 0; block < blocks; ++block) {
        const auto some = [&](unsigned n) {
          std::uint64_t rows = 0;
          for (int row = 0; row < 64; ++row) {
            if (one_in(n)) rows |= std::uint64_t{1} << row;
          }
          return rows & WordsOf(table, block)[kLive];
        };
        const auto each_name = [&](std::uint64_t rows, auto&& each) {
          for (; rows != 0; rows &= rows - 1) {
            each(name_of(block, std::countr_zero(rows)));
          }
        };
        for (std::size_t queue = 0; queue < kQueues; ++queue) {
          const std::uint64_t joins = some(3);
          table.Wait(block, queue, joins, seen_once ? 1 : 0);
          each_name(joins, [&](std::uint64_t name) {
            waits[queue][seen_once ? times - 1 : times].insert(name);
          });
          if (one_in(6)) {
            const std::uint64_t leaves = some(2);
            table.Withdraw(block, leaves, 0, 0, queue, queue + 1, 0, 0);
            each_name(leaves, [&](std::uint64_t name) {
              for (auto& [since, waiting] : waits[queue]) waiting.erase(name);
            });
          }
          std::set<std::uint64_t> expected_waiting;
          each_name(WordsOf(table, block)[kLive], [&](std::uint64_t name) {
            const bool waits_there = std::ranges::any_of(
                waits[queue],
                [&](const auto& since) { return since.second.contains(name); });
            if (waits_there) expected_waiting.insert(name);
          });
          std::set<std::uint64_t> told;
          each_name(table.Waiting(block, queue), [&](std::uint64_t name) {
            told.insert(name);
          });
          ASSERT_EQ(told, expected_waiting)
              << "seed " << seed << " tick " << now << " queue " << queue;
        }
        const std::uint64_t settled = some(one_in(40) ? 1 : 60);
        std::uint64_t count = 0;
        each_name(settled, [&](std::uint64_t name) {
          live.erase(name);
          ++count;
        });
        ASSERT_EQ(SettleCounted(table, block, settled), count);
      }
    }
  }
}

}  // namespace

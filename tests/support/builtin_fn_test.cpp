#include "lyra/support/builtin_fn.hpp"

#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/support/integral_operation.hpp"

namespace lyra::support {
namespace {

// An entry holds a fixed number of operand readings, and one stating more is
// refused where it is written rather than laid out past what an entry holds.
TEST(OperandReadingsTest, RefusesMoreReadingsThanAnEntryHolds) {
  using enum OperandReading;
  const OperandReadings most = {kHeld, kBits,     kNumber,
                                kHeld, kPosition, kMachine};
  EXPECT_EQ(most.All().size(), 6U);
  EXPECT_THROW(
      (OperandReadings{
          kHeld, kBits, kNumber, kHeld, kPosition, kMachine, kMachine}),
      InternalError);
}

// The readings are held in place, so they are listed from an entry that lasts
// and never from one a statement is about to end, whose list would name
// storage already gone by the time it is read.
template <typename Entry>
concept ListsItsReadings = requires { std::declval<Entry>().operands.All(); };
static_assert(ListsItsReadings<const RuntimeEntry&>);
static_assert(!ListsItsReadings<RuntimeEntry>);

// Every entry, found by asking for each one's declaration until the set
// refuses a value.
auto EveryEntry() -> std::vector<BuiltinFn> {
  std::vector<BuiltinFn> all;
  for (std::uint32_t i = 0;; ++i) {
    const auto fn = static_cast<BuiltinFn>(i);
    try {
      if (RuntimeEntryOf(fn).name.empty()) {
        return all;
      }
    } catch (const InternalError&) {
      return all;
    }
    all.push_back(fn);
  }
}

// An entry is over values of one kind, so it has one declaration: an operation
// over integral values states neither readings of its own nor another entry
// to stand in for it, and the entry a source-level one names for integral
// values is such an operation.
TEST(RuntimeEntryTest, AnEntryOverIntegralValuesIsThatOperationAlone) {
  const std::vector<BuiltinFn> entries = EveryEntry();
  ASSERT_GT(entries.size(), 300U);
  for (const BuiltinFn fn : entries) {
    const RuntimeEntry entry = RuntimeEntryOf(fn);
    if (entry.integral.has_value()) {
      EXPECT_TRUE(entry.operands.All().empty()) << entry.name;
      EXPECT_FALSE(entry.over_integral_values.has_value()) << entry.name;
      EXPECT_EQ(entry.name, IntegralOperationOf(*entry.integral).name);
    }
    if (entry.over_integral_values.has_value()) {
      EXPECT_TRUE(
          RuntimeEntryOf(*entry.over_integral_values).integral.has_value())
          << entry.name;
    }
  }
}

// The operands an entry says bound the run it writes are read as what bounds
// a run: positions where it starts and, for a queue's slice, where it ends,
// and a count where one counts it. An entry writing a run acts on the array it
// writes, so its first operand is never one of them.
TEST(RuntimeEntryTest, TheOperandsBoundingAWrittenRunAreReadAsItsBounds) {
  using enum OperandReading;
  std::size_t declaring = 0;
  for (const BuiltinFn fn : EveryEntry()) {
    const RuntimeEntry entry = RuntimeEntryOf(fn);
    if (!entry.writes_a_run.has_value()) {
      continue;
    }
    ++declaring;
    const WrittenRun& run = *entry.writes_a_run;
    EXPECT_GT(run.first_at, 0U) << entry.name;
    EXPECT_EQ(entry.operands.At(run.first_at), kPosition) << entry.name;
    std::visit(
        Overloaded{
            [&](const RunCountedBy& by) {
              EXPECT_GT(by.operand, 0U) << entry.name;
              EXPECT_LT(by.operand, entry.operands.All().size()) << entry.name;
              EXPECT_EQ(entry.operands.At(by.operand), kMachine) << entry.name;
            },
            [](const RunOfItsType&) {},
            [&](const RunBetweenPositions&) {
              EXPECT_EQ(entry.operands.At(run.first_at + 1), kPosition)
                  << entry.name;
            }},
        run.count);
  }
  EXPECT_EQ(declaring, 3U);
}

}  // namespace
}  // namespace lyra::support

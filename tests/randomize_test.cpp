// What `randomize()` draws, held against every answer there is. Each number
// stands for one small class, a few bits of variables under a few constraints
// drawn at random, so every assignment it can hold is listed and what the
// constraints make of each is worked out from the standard's own rules. The
// program Lyra builds states each condition twice, as a constraint and as a
// function's statement, so whether one holds is answered by the same text run
// as ordinary code.
//
// The numbers are the same in every run, so one tree gives one answer. Looking
// at numbers no run has looked at is a search, a program of its own, which
// also cuts what it finds down to the least that shows it.

#include <array>
#include <cstddef>
#include <cstdint>
#include <filesystem>
#include <format>
#include <gmock/gmock.h>
#include <gtest/gtest.h>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/held_record.hpp"
#include "tests/framework/legal_draws.hpp"
#include "tests/framework/random_class.hpp"
#include "tests/framework/randomize_check.hpp"

namespace {

using lyra::test::AllDifferent;
using lyra::test::Assignment;
using lyra::test::CheckRandomize;
using lyra::test::Condition;
using lyra::test::Constraint;
using lyra::test::Disagreement;
using lyra::test::DisagreementOf;
using lyra::test::Distribution;
using lyra::test::Guard;
using lyra::test::RandomArray;
using lyra::test::RandomClass;
using lyra::test::RandomClassOf;
using lyra::test::SharesOf;
using lyra::test::SolvedBefore;

constexpr int kPrograms = 27;

// The numbers of the classes program `program` holds, from the first up to but
// not including the last.
auto NumbersOf(int program) -> std::pair<std::size_t, std::size_t> {
  const std::size_t first =
      static_cast<std::size_t>(program) * lyra::test::kClassesAProgram;
  return {first, first + lyra::test::kClassesAProgram};
}

class Randomize : public testing::TestWithParam<int> {};

TEST_P(Randomize, DrawsWhatTheConstraintsAskFor) {
  const std::filesystem::path lyra = lyra::test::ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  const auto recorded_by_number = lyra::test::LoadByName<std::string>(
      lyra::test::ResolveDeclaredInput("tests/paths/llvm.randomize.yaml"));

  std::vector<RandomClass> classes;
  std::set<std::string> recorded;
  std::map<std::string, std::string> texts;
  const auto [first, end] = NumbersOf(GetParam());
  for (std::size_t number = first; number < end; ++number) {
    classes.push_back(RandomClassOf(number));
    if (const auto entry = recorded_by_number.find(std::to_string(number));
        entry != recorded_by_number.end()) {
      recorded.insert(std::format("{}: {}", number, entry->second));
    }
  }
  std::set<std::string> found;
  const auto findings = CheckRandomize(lyra, classes);
  for (std::size_t n = 0; n < findings.size(); ++n) {
    if (!findings[n]) {
      continue;
    }
    const std::size_t number = first + n;
    std::string entry = std::format("{}: {}", number, NameOf(*findings[n]));
    const auto* stopped = std::get_if<lyra::test::DidNotRun>(&*findings[n]);
    texts[entry] = std::format(
        "{}{}", stopped != nullptr ? stopped->said + "\n" : "",
        TextOf(classes[n], std::format("C{}", number)));
    found.insert(std::move(entry));
  }
  const auto departures = lyra::test::HoldToRecord(recorded, found);
  for (const std::string& entry : departures.not_recorded) {
    ADD_FAILURE() << entry << "\n" << texts[entry];
  }
  for (const std::string& entry : departures.no_longer_found) {
    ADD_FAILURE() << "no longer so, so its line in the record goes: " << entry;
  }
}

INSTANTIATE_TEST_SUITE_P(
    Classes, Randomize, testing::Range(0, kPrograms),
    [](const testing::TestParamInfo<int>& range) {
      const auto numbers = NumbersOf(range.param);
      return std::format("From{}To{}", numbers.first, numbers.second - 1);
    });

// A line under any other number is one no class is held to.
TEST(RandomizeRecord, NamesOnlyClassesThatAreDrawn) {
  std::set<std::string> drawn;
  for (std::size_t n = 0; n < NumbersOf(kPrograms).first; ++n) {
    drawn.insert(std::to_string(n));
  }
  for (const auto& [number, said] :
       lyra::test::LoadByName<std::string>(lyra::test::ResolveDeclaredInput(
           "tests/paths/llvm.randomize.yaml"))) {
    EXPECT_TRUE(drawn.contains(number)) << number;
  }
}

// Every assignment of two variables of two bits, `a` the lower two, with
// whether `a < b` holds as bit 0.
auto TwoOfTwoBits() -> std::vector<Assignment> {
  std::vector<Assignment> every;
  for (std::uint32_t values = 0; values < 16; ++values) {
    every.push_back(
        {.values = values, .holds = (values & 3U) < (values >> 2U) ? 1U : 0U});
  }
  return every;
}

auto ClassOf(std::vector<Constraint> constraints) -> RandomClass {
  return {
      .variables = {{.width = 2}, {.width = 2}},
      .array = std::nullopt,
      .constraints = std::move(constraints)};
}

auto Less() -> Condition {
  return {
      .loop = "",
      .expression = "(a < b)",
      .reads = 3,
      .calls = false,
      .index = 0};
}

// Calls that drew each of `values` in turn, `count` of them.
auto Drawing(std::span<const std::uint32_t> values, std::size_t count)
    -> std::vector<std::optional<std::uint32_t>> {
  std::vector<std::optional<std::uint32_t>> calls;
  for (std::size_t n = 0; n < count; ++n) {
    calls.emplace_back(values[n % values.size()]);
  }
  return calls;
}

// `a + 4 * b` for each `a < b`.
constexpr std::array<std::uint32_t, 6> kLesser{4, 8, 9, 12, 13, 14};

// A checker nothing fails says nothing, so each way to disagree is shown to it.
TEST(RandomizeCheck, SeesEachWayToDisagree) {
  const std::vector<Assignment> every = TwoOfTwoBits();
  const RandomClass hard = ClassOf({{.body = Less()}});
  EXPECT_EQ(DisagreementOf(hard, every, Drawing(kLesser, 600)), std::nullopt);

  auto once_failed = Drawing(kLesser, 600);
  once_failed[7] = std::nullopt;
  EXPECT_EQ(
      DisagreementOf(hard, every, once_failed),
      Disagreement::kFailedWithAnswer);
  auto once_broken = Drawing(kLesser, 600);
  once_broken[7] = 5;
  EXPECT_EQ(
      DisagreementOf(hard, every, once_broken),
      Disagreement::kBrokeHardConstraint);
  EXPECT_EQ(
      DisagreementOf(
          hard, every,
          Drawing(std::to_array<std::uint32_t>({4, 4, 8, 9, 12, 13, 14}), 600)),
      Disagreement::kWrongShares);

  const RandomClass soft = ClassOf({{.body = Less(), .soft = true}});
  EXPECT_EQ(
      DisagreementOf(soft, every, once_broken),
      Disagreement::kDroppedSoftConstraint);

  const RandomClass none = ClassOf(
      {{.body = Less()},
       {.body = Distribution{
            .subject = 1, .items = {{.weight = 1}}, .default_weight = 0}}});
  const std::vector<std::optional<std::uint32_t>> all_failed(600);
  EXPECT_EQ(DisagreementOf(none, every, all_failed), std::nullopt);
  EXPECT_EQ(
      DisagreementOf(none, every, once_failed),
      Disagreement::kDrewWithoutAnswer);
}

// Where part of an answer is chosen ahead of the rest a call may fail, and
// still may not fail always or draw what is no answer.
TEST(RandomizeCheck, LetsAnEarlyChoiceFailSomeCalls) {
  const std::vector<Assignment> every = TwoOfTwoBits();
  RandomClass cyclic = ClassOf({{.body = Less()}});
  cyclic.variables[0].cyclic = true;
  auto once_failed = Drawing(kLesser, 600);
  once_failed[7] = std::nullopt;
  EXPECT_EQ(DisagreementOf(cyclic, every, once_failed), std::nullopt);
  EXPECT_EQ(
      DisagreementOf(
          cyclic, every, std::vector<std::optional<std::uint32_t>>(600)),
      Disagreement::kFailedWithAnswer);
  once_failed[8] = 5;
  EXPECT_EQ(
      DisagreementOf(cyclic, every, once_failed),
      Disagreement::kBrokeHardConstraint);
}

// An array of a drawn class holds at most two elements, so what asks for more
// has no answer and every call fails; and one class Lyra does not build costs
// the classes beside it nothing.
TEST(RandomizeCheck, HoldsAClassToWhatItsArrayCanHoldAndNamesTheOneNotBuilt) {
  const auto over_an_array = [](std::string expression) {
    RandomClass drawn = ClassOf(
        {{.body = Condition{
              .loop = "",
              .expression = std::move(expression),
              .reads = 0,
              .calls = false,
              .index = 0}}});
    drawn.array = RandomArray{.width = 1, .is_signed = false};
    return drawn;
  };
  const auto findings = CheckRandomize(
      lyra::test::ResolveLyra(),
      {over_an_array("(q.size() > 2)"), over_an_array("(q.size() > 0)"),
       over_an_array("(undeclared == 1)")});
  ASSERT_EQ(findings.size(), 3U);
  EXPECT_EQ(findings[0], std::nullopt);
  EXPECT_EQ(findings[1], std::nullopt);
  ASSERT_TRUE(findings[2].has_value());
  const auto* stopped = std::get_if<lyra::test::DidNotRun>(&*findings[2]);
  ASSERT_NE(stopped, nullptr);
  EXPECT_THAT(stopped->said, testing::HasSubstr("undeclared"));
}

auto ShareOfA(const std::map<std::uint32_t, double>& shares, std::uint32_t a)
    -> double {
  double share = 0;
  for (const auto& [values, of] : shares) {
    share += (values & 3U) == a ? of : 0;
  }
  return share;
}

TEST(RandomizeCheck, WorksOutHowOftenEachAnswerIsDue) {
  const std::vector<Assignment> every = TwoOfTwoBits();
  // Uniform over all six answers, three of which have `a` at 0 (LRM 18.5.9).
  EXPECT_DOUBLE_EQ(
      ShareOfA(SharesOf(ClassOf({{.body = Less()}}), every), 0), 0.5);
  // With `a` solved first, uniform over its three values.
  EXPECT_NEAR(
      ShareOfA(
          SharesOf(
              ClassOf(
                  {{.body = Less()},
                   {.body = SolvedBefore{.first = 0, .after = 1}}}),
              every),
          0),
      1.0 / 3, 1e-12);
  // An item no answer is of leaves the others their weights between them (LRM
  // 18.5.3): `a` is never 3, so its 5 goes to nothing.
  const Distribution weighed{
      .subject = 0,
      .items =
          {{.low = 0, .high = 0, .weight = 1, .per_value = true},
           {.low = 1, .high = 2, .weight = 2, .per_value = true},
           {.low = 3, .high = 3, .weight = 5, .per_value = true}},
      .default_weight = 0};
  EXPECT_NEAR(
      ShareOfA(
          SharesOf(ClassOf({{.body = Less()}, {.body = weighed}}), every), 0),
      1.0 / 5, 1e-12);
  // Asked for only where `a < b` does not hold, which is at no answer, it
  // weighs nothing.
  EXPECT_DOUBLE_EQ(
      ShareOfA(
          SharesOf(
              ClassOf(
                  {{.body = Less()},
                   {.body = weighed,
                    .soft = false,
                    .guard = Guard{.condition = Less(), .negated = true}}}),
              every),
          0),
      0.5);
  // `unique` leaves twelve of the sixteen.
  EXPECT_EQ(
      SharesOf(ClassOf({{.body = AllDifferent{.variables = {0, 1}}}}), every)
          .size(),
      12U);
}

}  // namespace

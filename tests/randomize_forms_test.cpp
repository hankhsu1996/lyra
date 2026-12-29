// The forms of constraint `randomize()` promises to draw evenly, each held to
// it. What is legal is said a second time in C++, which shares nothing with
// the solver, so a wrong reading of a constraint shows whichever of the two
// has it.
//
// The numbers drawn from are the same in every run, so one tree gives one
// answer.

#include <algorithm>
#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <gtest/gtest.h>
#include <iterator>
#include <optional>
#include <set>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

#include "conformance/framework/process.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/draw_tally.hpp"
#include "tests/framework/held_record.hpp"
#include "tests/framework/random_form.hpp"
#include "tests/framework/random_form_check.hpp"

namespace {

using lyra::test::DrawTally;
using lyra::test::EvenDrawOf;
using lyra::test::Flat;
using lyra::test::FormFinding;
using lyra::test::FormMiss;
using lyra::test::FormProgram;
using lyra::test::FormSize;
using lyra::test::FormValues;
using lyra::test::kListedElements;
using lyra::test::kListedWidths;
using lyra::test::NumberSource;
using lyra::test::RandomForm;
using lyra::test::RandomForms;
using lyra::test::SizeName;

// A size that every value of most forms can be tried at.
constexpr FormSize kSmall{.elements = 2, .width = 8, .state = 0};

// Enough that a share off by a tenth shows, where there are few cells.
constexpr std::size_t kDraws = 32768;

auto NameOfForm(const testing::TestParamInfo<RandomForm>& form) -> std::string {
  return std::string{form.param.name};
}

class RandomizeForm : public testing::TestWithParam<RandomForm> {};

TEST_P(RandomizeForm, IsDrawnAsPromised) {
  const RandomForm& form = GetParam();
  const auto directory = conformance::framework::MakeScratchDir();
  ASSERT_TRUE(directory.has_value()) << directory.error();
  const FormProgram program{
      lyra::test::ResolveLyra(), *directory, form, kListedElements,
      kListedWidths};
  std::set<std::string> not_even;
  for (const unsigned width : kListedWidths) {
    for (const std::size_t elements : kListedElements) {
      const std::optional<FormFinding> miss = program.MissAt(elements, width);
      if (!miss.has_value()) {
        continue;
      }
      if (miss->miss == FormMiss::kNotEven) {
        not_even.insert(SizeName(elements, width));
      } else {
        ADD_FAILURE() << SizeName(elements, width) << " " << NameOf(miss->miss)
                      << ": " << miss->shown << "\n"
                      << TextOf(form);
      }
    }
  }
  const auto departures = lyra::test::HoldToRecord(
      lyra::test::SizesRecordedNotEven()[std::string{form.name}], not_even);
  for (const std::string& size : departures.not_recorded) {
    ADD_FAILURE() << size << " not drawn evenly:\n" << TextOf(form);
  }
  for (const std::string& size : departures.no_longer_found) {
    ADD_FAILURE() << size << " drawn evenly, so it leaves the record";
  }

  // Where the standard has some values drawn more often than others, what is
  // legal does not say how often.
  std::function<FormValues(NumberSource&)> reference;
  if (!form.weighed) {
    reference = EvenDrawOf(form, kSmall);
  } else if (form.draw != nullptr) {
    reference = [&](NumberSource& from) { return form.draw(from, kSmall); };
  }
  if (reference) {
    const auto differs = program.DifferenceAt(kSmall, kDraws, reference);
    EXPECT_FALSE(differs.has_value())
        << NameOf(differs->miss) << ": " << differs->shown << "\n"
        << TextOf(form);
  }
}

INSTANTIATE_TEST_SUITE_P(
    Forms, RandomizeForm, testing::ValuesIn(RandomForms()), NameOfForm);

// A line under any other name is one no form is held to.
TEST(RandomizeFormRecord, NamesOnlyFormsThatAreDrawn) {
  for (const auto& [name, sizes] : lyra::test::SizesRecordedNotEven()) {
    EXPECT_TRUE(std::ranges::contains(RandomForms(), name, &RandomForm::name))
        << name;
  }
}

// How the draws of two samplers are told apart, over `kDraws` of each.
auto DifferenceOf(
    const std::function<FormValues(NumberSource&)>& one,
    const std::function<FormValues(NumberSource&)>& other)
    -> std::optional<std::string> {
  NumberSource from_one{1};
  NumberSource from_other{2};
  DrawTally of_one{[&] { return Flat(other(from_other)); }};
  DrawTally of_other = of_one;
  for (std::size_t n = 0; n < kDraws; ++n) {
    of_one.Add(Flat(one(from_one)));
    of_other.Add(Flat(other(from_other)));
  }
  return of_one.DifferenceFrom(of_other);
}

// What a larger size is held to is a draw written for the form alone, so that
// draw is itself held to what is legal, and to giving each legal value the same
// chance where the form weighs none.
class WrittenDraw : public testing::TestWithParam<RandomForm> {};

auto FormsWithAWrittenDraw() -> std::vector<RandomForm> {
  std::vector<RandomForm> forms;
  std::ranges::copy_if(
      RandomForms(), std::back_inserter(forms),
      [](const RandomForm& form) { return form.draw != nullptr; });
  return forms;
}

TEST_P(WrittenDraw, GivesEachLegalValueItsChance) {
  const RandomForm& form = GetParam();
  NumberSource from{3};
  for (const std::size_t elements : kListedElements) {
    for (std::uint64_t state = 0; state < 8; ++state) {
      const FormSize size{.elements = elements, .width = 16, .state = state};
      for (int n = 0; n < 20; ++n) {
        const FormValues drawn = form.draw(from, size);
        ASSERT_TRUE(form.legal(drawn, size))
            << elements << " elements, state " << state;
      }
    }
  }
  if (form.weighed) {
    return;
  }
  const auto differs = DifferenceOf(
      [&](NumberSource& numbers) { return form.draw(numbers, kSmall); },
      EvenDrawOf(form, kSmall));
  EXPECT_EQ(differs, std::nullopt);
}

INSTANTIATE_TEST_SUITE_P(
    Forms, WrittenDraw, testing::ValuesIn(FormsWithAWrittenDraw()), NameOfForm);

// Eight numbers of sixteen bits, drawn freely.
auto Free(NumberSource& from) -> FormValues {
  FormValues out(1);
  for (int i = 0; i < 8; ++i) {
    out[0].push_back(from.Bits(16));
  }
  return out;
}

// One way a sampler goes wrong, each legal for the constraint it stands under.
struct FaultySampler {
  std::string_view name;
  std::function<FormValues(NumberSource&)> faulty;
  std::function<FormValues(NumberSource&)> right = Free;
};

auto FaultySamplers() -> std::vector<FaultySampler> {
  // Below 100 in one mode and anything in the other, the mode drawn first.
  const auto in_mode = [](NumberSource& from, bool low) {
    return FormValues{
        {low ? from.Below(100) : from.Bits(8), low ? std::uint64_t{0} : 1}};
  };
  return {
      {.name = "BranchWithoutItsWeight",
       .faulty =
           [=](NumberSource& from) {
             return in_mode(from, from.Below(2) == 0);
           },
       .right =
           [=](NumberSource& from) {
             return in_mode(from, from.Below(356) < 100);
           }},
      {.name = "TopTwentiethNeverGiven",
       .faulty =
           [](NumberSource& from) {
             FormValues out = Free(from);
             out[0][3] = from.Below(62259);
             return out;
           }},
      {.name = "SmallValuesFavoured",
       .faulty =
           [](NumberSource& from) {
             FormValues out = Free(from);
             if (from.Below(8) == 0) {
               out[0][3] = std::min(out[0][3], from.Bits(16));
             }
             return out;
           }},
      {.name = "FewerOnesFavoured",
       .faulty =
           [](NumberSource& from) {
             FormValues out = Free(from);
             if (from.Below(8) == 0) {
               out[0][3] &= from.Bits(16);
             }
             return out;
           }},
      {.name = "TwoFreeNumbersTied",
       .faulty =
           [](NumberSource& from) {
             FormValues out = Free(from);
             if (from.Below(16) == 0) {
               out[0][4] = out[0][3];
             }
             return out;
           }},
      {.name = "PartOfTheLastAnswerReused",
       .faulty =
           [last = std::uint64_t{0}](NumberSource& from) mutable {
             FormValues out = Free(from);
             if (from.Below(16) == 0) {
               out[0][3] = last;
             }
             last = out[0][3];
             return out;
           }},
      // One of those looked at, since no other can be seen.
      {.name = "OneParityLeftOut",
       .faulty =
           [parity =
                lyra::test::ParitiesLookedAt(8).front()](NumberSource& from) {
             while (true) {
               FormValues out = Free(from);
               std::uint64_t odd = 0;
               for (std::size_t i = 0; i < parity.size(); ++i) {
                 odd ^= parity[i] & out[0][i];
               }
               if (std::popcount(odd) % 2 == 0) {
                 return out;
               }
             }
           }},
      // In order, where the second number is the least that completes the
      // first.
      {.name = "FirstCompletionTaken",
       .faulty =
           [](NumberSource& from) {
             const std::uint64_t first = from.Below(255);
             return FormValues{{first, first + 1}};
           },
       .right =
           [](NumberSource& from) {
             while (true) {
               const std::uint64_t first = from.Below(256);
               const std::uint64_t second = from.Below(256);
               if (first < second) {
                 return FormValues{{first, second}};
               }
             }
           }},
  };
}

class Faulty : public testing::TestWithParam<FaultySampler> {};

TEST_P(Faulty, IsToldFromTheRightOne) {
  EXPECT_NE(DifferenceOf(GetParam().faulty, GetParam().right), std::nullopt);
  EXPECT_EQ(DifferenceOf(GetParam().right, GetParam().right), std::nullopt);
}

INSTANTIATE_TEST_SUITE_P(
    Samplers, Faulty, testing::ValuesIn(FaultySamplers()),
    [](const testing::TestParamInfo<FaultySampler>& sampler) {
      return std::string{sampler.param.name};
    });

// A form whose C++ says something else than its constraints do is told apart
// from both sides: what is drawn is called illegal, or a failure is called one
// with an answer.
TEST(RandomizeFormCheck, SeesTheTwoStatementsOfAFormDisagree) {
  const RandomForm lying{
      .name = "lying",
      .variables = {{.name = "x", .bits = std::nullopt}},
      .constraints = "foreach (x[i]) x[i] < 10;",
      .legal = [](const FormValues& v, const FormSize&) {
        return std::ranges::max(v[0]) < 9;
      }};
  RandomForm none = lying;
  none.constraints = "x[0] < 1; x[0] > 1;";
  constexpr std::array<std::size_t, 1> kOne{8};
  constexpr std::array<unsigned, 1> kByte{8};
  const auto miss_of = [&](const RandomForm& form) {
    const auto directory = conformance::framework::MakeScratchDir();
    EXPECT_TRUE(directory.has_value());
    return FormProgram{lyra::test::ResolveLyra(), *directory, form, kOne, kByte}
        .MissAt(8, 8);
  };
  const std::optional<FormFinding> illegal = miss_of(lying);
  ASSERT_TRUE(illegal.has_value());
  EXPECT_EQ(illegal->miss, lyra::test::FormMiss::kIllegal);
  const std::optional<FormFinding> failed = miss_of(none);
  ASSERT_TRUE(failed.has_value());
  EXPECT_EQ(failed->miss, lyra::test::FormMiss::kFailedWithAnswer);

  // A run stopped by anything else is no answer about the constraints.
  RandomForm stopped = lying;
  stopped.declares =
      "function void pre_randomize(); $fatal(1, \"stopped\"); endfunction";
  EXPECT_THROW(miss_of(stopped), std::runtime_error);
}

}  // namespace

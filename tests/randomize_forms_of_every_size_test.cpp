// What `randomize_forms_tests` asks of a few sizes of each form of constraint,
// asked of every number of elements up to the last of those sizes before the
// first recorded as not drawn evenly, and there against the draws of a sampler
// written for the form alone. What a recorded size draws has still to be legal.

#include <cstddef>
#include <gtest/gtest.h>
#include <optional>
#include <ranges>
#include <set>
#include <string>
#include <vector>

#include "conformance/framework/process.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/random_form.hpp"
#include "tests/framework/random_form_check.hpp"

namespace {

using lyra::test::FormFinding;
using lyra::test::FormProgram;
using lyra::test::FormSize;
using lyra::test::kListedElements;
using lyra::test::kListedWidths;
using lyra::test::NumberSource;
using lyra::test::RandomForm;
using lyra::test::RandomForms;
using lyra::test::SizeName;

// One of those the samplers are written for.
constexpr unsigned kComparedWidth = 16;

// How many elements are drawn to compare a form. A draw takes as long as it has
// elements, up to ten milliseconds for each, so a larger size is drawn less
// often and every form takes about as long.
constexpr std::size_t kElementsDrawn = 32768;

class RandomizeFormOfEverySize : public testing::TestWithParam<RandomForm> {};

TEST_P(RandomizeFormOfEverySize, IsDrawnAsPromised) {
  const RandomForm& form = GetParam();
  const std::set<std::string> not_even =
      lyra::test::SizesRecordedNotEven()[std::string{form.name}];
  // The last number of elements listed before the first recorded.
  const auto most_even = [&](unsigned width) {
    std::size_t most = 0;
    for (const std::size_t elements : kListedElements) {
      if (not_even.contains(SizeName(elements, width))) {
        break;
      }
      most = elements;
    }
    return most;
  };

  const auto directory = conformance::framework::MakeScratchDir();
  ASSERT_TRUE(directory.has_value()) << directory.error();
  std::vector<std::size_t> every;
  for (std::size_t n = 1; n <= kListedElements.back(); ++n) {
    every.push_back(n);
  }
  const FormProgram program{
      lyra::test::ResolveLyra(), *directory, form, every, kListedWidths};
  const auto hold = [&](std::size_t elements, unsigned width,
                        const std::optional<FormFinding>& found) {
    EXPECT_FALSE(found.has_value())
        << SizeName(elements, width) << " " << NameOf(found->miss) << ": "
        << found->shown << "\n"
        << TextOf(form);
  };
  for (const unsigned width : kListedWidths) {
    for (const std::size_t elements :
         every | std::views::take(most_even(width))) {
      hold(elements, width, program.MissAt(elements, width));
    }
    for (const std::size_t elements : kListedElements) {
      if (not_even.contains(SizeName(elements, width))) {
        hold(elements, width, program.WrongAnswerAt(elements, width));
      }
    }
  }

  const FormSize largest{
      .elements = most_even(kComparedWidth),
      .width = kComparedWidth,
      .state = 0};
  if (form.draw != nullptr && largest.elements > 0) {
    hold(
        largest.elements, largest.width,
        program.DifferenceAt(
            largest, kElementsDrawn / largest.elements,
            [&](NumberSource& from) { return form.draw(from, largest); }));
  }
}

INSTANTIATE_TEST_SUITE_P(
    Forms, RandomizeFormOfEverySize, testing::ValuesIn(RandomForms()),
    [](const testing::TestParamInfo<RandomForm>& form) {
      return std::string{form.param.name};
    });

}  // namespace

// What `randomize_forms_tests` asks of a few sizes of each form of constraint,
// asked of those and of every number of elements up to the last of them before
// the first with no even draw, and there against the draws of a sampler written
// for the form alone.

#include <algorithm>
#include <cstddef>
#include <gtest/gtest.h>
#include <optional>
#include <set>
#include <string>
#include <vector>

#include "conformance/framework/process.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/random_form.hpp"
#include "tests/framework/random_form_check.hpp"

namespace {

using lyra::test::FormFinding;
using lyra::test::FormMiss;
using lyra::test::FormProgram;
using lyra::test::FormSize;
using lyra::test::kListedElements;
using lyra::test::kListedWidths;
using lyra::test::MissBySize;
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
  const MissBySize recorded =
      lyra::test::SizesRecorded(lyra::test::kFormsRecord)[form.name];
  // The last number of elements listed before the first recorded with no even
  // draw.
  const auto most_even = [&](unsigned width) {
    std::size_t most = 0;
    for (const std::size_t elements : kListedElements) {
      const auto found = recorded.find(SizeName(elements, width));
      if (found != recorded.end() && found->second != FormMiss::kTooMuchWork) {
        break;
      }
      most = elements;
    }
    return most;
  };

  const auto directory = conformance::framework::MakeScratchDir();
  ASSERT_TRUE(directory.has_value()) << directory.error();
  const std::vector<std::size_t> every = lyra::test::EveryElementCount();
  const FormProgram program{
      lyra::test::ResolveLyra(), *directory, form, every, kListedWidths};
  std::set<std::string> past_even;
  for (const unsigned width : kListedWidths) {
    for (const std::size_t elements : every) {
      if (elements > most_even(width) &&
          !std::ranges::contains(kListedElements, elements)) {
        past_even.insert(SizeName(elements, width));
      }
    }
  }
  for (const auto& [size, miss] : recorded) {
    EXPECT_FALSE(past_even.contains(size))
        << size << " is recorded, and nothing asks it";
  }
  for (const std::string& departure :
       program.DeparturesFrom(recorded, past_even)) {
    ADD_FAILURE() << departure;
  }

  const FormSize largest{
      .elements = most_even(kComparedWidth),
      .width = kComparedWidth,
      .state = 0};
  if (form.draw != nullptr && largest.elements > 0) {
    const std::optional<FormFinding> differs = program.DifferenceAt(
        largest, kElementsDrawn / largest.elements,
        [&](NumberSource& from) { return form.draw(from, largest); });
    EXPECT_FALSE(differs.has_value())
        << SizeName(largest.elements, largest.width) << " "
        << NameOf(differs->miss) << ": " << differs->shown << "\n"
        << TextOf(form, largest.elements);
  }
}

INSTANTIATE_TEST_SUITE_P(
    Forms, RandomizeFormOfEverySize, testing::ValuesIn(RandomForms()),
    [](const testing::TestParamInfo<RandomForm>& form) {
      return form.param.name;
    });

}  // namespace

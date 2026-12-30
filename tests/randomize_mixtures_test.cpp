// Ordinary relations meeting over the same values, every set of up to three
// held to what `randomize()` promises of a constraint that is listed. So what
// falls short is found whether or not anybody thought of it, and the least of
// the sets that do is the smallest program that shows it.

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <map>
#include <ostream>
#include <set>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "conformance/framework/process.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/random_form.hpp"
#include "tests/framework/random_form_check.hpp"

namespace lyra::test {

// A mixture and what is asked of it. At a size where some of its relations fall
// short by themselves it does so for a reason already written down, so it is
// left out there until they no longer do. The test framework finds how to print
// a parameter by the parameter's own namespace, which is why this one has a
// name.
struct AskedMixture {
  RandomForm form;
  MissBySize recorded;
  std::set<std::string> left_out;

  friend auto PrintTo(const AskedMixture& mixture, std::ostream* out) -> void {
    *out << mixture.form.name;
  }
};

}  // namespace lyra::test

namespace {

using lyra::test::AskedMixture;
using lyra::test::FormMiss;
using lyra::test::FormProgram;
using lyra::test::FormSize;
using lyra::test::FormValues;
using lyra::test::FormVariable;
using lyra::test::MissBySize;
using lyra::test::RandomMixture;
using lyra::test::RandomMixtures;
using lyra::test::SizeName;
using lyra::test::SizeNames;
using lyra::test::SizesRecorded;

constexpr std::string_view kMixturesRecord =
    "tests/paths/llvm.randomize_mixtures.yaml";

// Few values and many, narrow and wide.
constexpr std::array<std::size_t, 2> kElements{8, 32};
constexpr std::array<unsigned, 2> kWidths{8, 32};

// The sizes that fall short, by the mixture's name.
using Record = std::map<std::string, MissBySize>;

// The mixtures asked at any size, where `record` is what falls short.
auto MixturesAsked(const Record& record) -> std::vector<AskedMixture> {
  const std::vector<RandomMixture> all = RandomMixtures();
  const auto recorded_of = [&](const RandomMixture& mixture) {
    const auto found = record.find(mixture.form.name);
    return found == record.end() ? MissBySize{} : found->second;
  };
  std::vector<AskedMixture> asked;
  for (const RandomMixture& mixture : all) {
    std::set<std::string> left_out;
    for (const RandomMixture& other : all) {
      if (other.relations.size() < mixture.relations.size() &&
          std::ranges::includes(mixture.relations, other.relations)) {
        for (const auto& [size, miss] : recorded_of(other)) {
          left_out.insert(size);
        }
      }
    }
    if (left_out.size() < kElements.size() * kWidths.size()) {
      asked.push_back(
          {.form = mixture.form,
           .recorded = recorded_of(mixture),
           .left_out = std::move(left_out)});
    }
  }
  return asked;
}

class RandomizeMixture : public testing::TestWithParam<AskedMixture> {};

TEST_P(RandomizeMixture, IsDrawnAsPromised) {
  const auto& [form, recorded, left_out] = GetParam();
  const auto directory = conformance::framework::MakeScratchDir();
  ASSERT_TRUE(directory.has_value()) << directory.error();
  const FormProgram program{
      lyra::test::ResolveLyra(), *directory, form, kElements, kWidths};
  for (const std::string& departure :
       program.DeparturesFrom(recorded, left_out)) {
    ADD_FAILURE() << departure;
  }
}

INSTANTIATE_TEST_SUITE_P(
    Mixtures, RandomizeMixture,
    testing::ValuesIn(MixturesAsked(SizesRecorded(kMixturesRecord))),
    [](const testing::TestParamInfo<AskedMixture>& mixture) {
      return mixture.param.form.name;
    });

// A line under any other name, or of a size asked nowhere or left out, is one
// no program is held to.
TEST(RandomizeMixtureRecord, NamesOnlyMixturesAndSizesThatAreAsked) {
  const Record record = SizesRecorded(kMixturesRecord);
  const std::vector<AskedMixture> asked = MixturesAsked(record);
  const std::set<std::string> every = SizeNames(kElements, kWidths);
  for (const auto& [name, sizes] : record) {
    const auto mixture = std::ranges::find(
        asked, name, [](const AskedMixture& one) { return one.form.name; });
    ASSERT_NE(mixture, asked.end()) << name;
    for (const auto& [size, miss] : sizes) {
      EXPECT_TRUE(every.contains(size) && !mixture->left_out.contains(size))
          << name << ", " << size;
    }
  }
}

// A size recorded of one mixture leaves out that size of every mixture that
// holds all of it, and nothing else, so taking it away asks them there again.
TEST(RandomMixtures, AreLeftOutWhereALesserOneIsRecorded) {
  const std::string recorded = SizeName(32, 8);
  for (const AskedMixture& mixture :
       MixturesAsked({{"order_and_kind", {{recorded, FormMiss::kUneven}}}})) {
    const std::string& name = mixture.form.name;
    const bool holds_more = name != "order_and_kind" &&
                            name.contains("order_and_") &&
                            name.contains("_and_kind");
    EXPECT_EQ(
        mixture.left_out,
        holds_more ? std::set<std::string>{recorded} : std::set<std::string>{})
        << name;
  }
}

// Every mixture has an answer, so a call that returns 0 is wrong.
TEST(RandomMixtures, AreAllMetByTheSameValues) {
  for (const RandomMixture& mixture : RandomMixtures()) {
    for (const std::size_t elements : kElements) {
      FormValues values;
      for (const FormVariable& variable : mixture.form.variables) {
        std::vector<std::uint64_t>& held = values.emplace_back(elements, 0);
        for (std::size_t i = 0; i < elements; ++i) {
          if (variable.name == "x") {
            held[i] = (4 * i) + 4;
          } else if (variable.name == "y") {
            held[i] = 4;
          }
        }
      }
      EXPECT_TRUE(mixture.form.legal(
          values, FormSize{.elements = elements, .width = 8}))
          << mixture.form.name << ", " << elements;
    }
  }
}

}  // namespace

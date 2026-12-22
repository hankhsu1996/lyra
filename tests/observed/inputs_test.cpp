#include "lyra/observed/inputs.hpp"

#include <array>
#include <filesystem>
#include <format>
#include <fstream>
#include <gtest/gtest.h>
#include <optional>
#include <string>
#include <variant>
#include <vector>

#include "lyra/statistics/statistics.hpp"

namespace {

using lyra::observed::CurrentAnswers;
using lyra::observed::EncodeInput;
using lyra::observed::EncodeObservedInputs;
using lyra::observed::EnvironmentRead;
using lyra::observed::FileContentRead;
using lyra::observed::Inputs;
using lyra::observed::ObservedInput;
using lyra::statistics::CorruptedCacheEntry;
using lyra::statistics::DigestMismatch;
using lyra::statistics::MissReason;

// A build that got two answers to one question observed no one set of inputs,
// and says which question it was; a question about what the build itself
// writes is no input, however many answers it got.
TEST(ObservedInputs, ASecondAnswerNamesItsQuestionUnlessTheBuildWroteIt) {
  const std::filesystem::path written = "/build/writes/lyra.lock";
  Inputs inputs;
  inputs.Record(FileContentRead{.path = written}, "before");
  inputs.Record(FileContentRead{.path = written}, "after");
  inputs.Record(EnvironmentRead{.name = "LYRA_TEST_SET"}, "1");
  const std::array own_outputs{written};
  const auto settled = inputs.Settled(own_outputs);
  ASSERT_TRUE(settled.has_value()) << settled.error().modified_input;
  EXPECT_EQ(settled->size(), 1U);

  inputs.Record(EnvironmentRead{.name = "LYRA_TEST_SET"}, "2");
  const auto unsettled = inputs.Settled(own_outputs);
  ASSERT_FALSE(unsettled.has_value());
  EXPECT_EQ(
      unsettled.error().modified_input,
      "the environment variable LYRA_TEST_SET");
}

// Inputs an earlier build kept answer as they did then, or name the first
// question that answers otherwise now; bytes that do not read back as inputs
// are a damaged entry.
TEST(ObservedInputs, KeptInputsNameTheFirstQuestionAnsweredOtherwise) {
  const auto dir =
      std::filesystem::path(::testing::TempDir()) / "observed_mismatch";
  std::filesystem::create_directories(dir);
  const auto file = dir / "read.sv";
  std::ofstream(file) << "now\n";
  const lyra::observed::Input read = FileContentRead{.path = file};

  Inputs asked;
  CurrentAnswers answers(asked);
  const std::string holding = EncodeObservedInputs({ObservedInput{
      .input = EncodeInput(read), .answer = lyra::observed::AnswerNow(read)}});
  EXPECT_FALSE(answers.MismatchOf(holding).has_value());

  const std::string changed = EncodeObservedInputs(
      {ObservedInput{.input = EncodeInput(read), .answer = "then"}});
  const std::optional<MissReason> mismatch = answers.MismatchOf(changed);
  ASSERT_TRUE(mismatch.has_value());
  ASSERT_TRUE(std::holds_alternative<DigestMismatch>(*mismatch));
  EXPECT_EQ(
      std::get<DigestMismatch>(*mismatch).changed_input,
      std::format("the contents of '{}'", file.string()));

  const std::optional<MissReason> unreadable =
      answers.MismatchOf("not a set of inputs");
  ASSERT_TRUE(unreadable.has_value());
  EXPECT_TRUE(std::holds_alternative<CorruptedCacheEntry>(*unreadable));
}

}  // namespace

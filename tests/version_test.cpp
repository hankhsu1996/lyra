// What a `lyra` says of the build it is, which is what a bug report names it
// by. The commit is a fact of the checkout, so what is held is its form, and
// the tests are run in one.

#include <filesystem>
#include <gmock/gmock.h>
#include <gtest/gtest.h>
#include <string>
#include <vector>

#include "conformance/framework/process.hpp"
#include "conformance/framework/process_matchers.hpp"
#include "tests/framework/cli_fixture.hpp"

namespace {

using conformance::framework::ExitedWithCode;
using conformance::framework::RunChildProcess;
using lyra::test::ResolveDeclaredInput;
using lyra::test::ResolveLyra;
using testing::HasSubstr;
using testing::IsEmpty;
using testing::MatchesRegex;
using testing::Ne;

TEST(LyraVersion, NamesTheVersionAndTheCommit) {
  const auto lyra = ResolveDeclaredInput("lyra");
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  const auto said =
      RunChildProcess(lyra, std::vector<std::string>{"--version"});
  EXPECT_THAT(said, ExitedWithCode(0)) << said.stderr_text;
  EXPECT_THAT(
      said.stdout_text,
      MatchesRegex("lyra [0-9]+\\.[0-9]+\\.[0-9]+ \\([0-9a-f]{40}\\)\n"));
  EXPECT_THAT(said.stderr_text, IsEmpty());
}

TEST(LyraVersion, SaysWhereNoCommitIsRecorded) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  const auto said =
      RunChildProcess(lyra, std::vector<std::string>{"--version"});
  EXPECT_THAT(said, ExitedWithCode(0)) << said.stderr_text;
  EXPECT_THAT(
      said.stdout_text,
      MatchesRegex("lyra [0-9]+\\.[0-9]+\\.[0-9]+ \\(no commit recorded\\)\n"));
}

// It is a command line of its own, which the help lists and no command takes.
TEST(LyraVersion, BelongsToNoCommand) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  const auto help = RunChildProcess(lyra, std::vector<std::string>{"--help"});
  EXPECT_THAT(help.stdout_text, HasSubstr("`lyra --version`"));
  const auto command =
      RunChildProcess(lyra, std::vector<std::string>{"build", "--version"});
  EXPECT_THAT(command, ExitedWithCode(Ne(0)));
  EXPECT_THAT(
      command.stderr_text,
      HasSubstr("unknown command line argument '--version'"));
}

}  // namespace

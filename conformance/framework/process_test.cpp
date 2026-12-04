// How a test judges a child it ran: a child that did not exit by itself never
// reads as one that succeeded, whatever ended it. And what a child is given to
// run in: the time left of its case, and a directory of its own.

#include "conformance/framework/process.hpp"

#include <chrono>
#include <csignal>
#include <cstdlib>
#include <filesystem>
#include <gmock/gmock.h>
#include <gtest/gtest.h>
#include <optional>
#include <string>
#include <variant>
#include <vector>

#include "conformance/framework/process_matchers.hpp"

namespace {

using conformance::framework::CouldNotRun;
using conformance::framework::Describe;
using conformance::framework::Exited;
using conformance::framework::ExitedWithCode;
using conformance::framework::FindOnPath;
using conformance::framework::MakeScratchDir;
using conformance::framework::RunChildProcessUntilItWrites;
using conformance::framework::RunShellScript;
using conformance::framework::Signalled;
using conformance::framework::StoppedOnCue;
using conformance::framework::TestTimedOut;
using conformance::framework::TimedOut;
using conformance::framework::TimeLeft;
using testing::Not;
using namespace std::chrono_literals;

TEST(ChildProcess, AnExitIsJudgedByItsCode) {
  const auto ran = RunShellScript("exit 3");
  EXPECT_THAT(ran, ExitedWithCode(3));
  EXPECT_THAT(ran, Not(ExitedWithCode(0)));
}

TEST(ChildProcess, ASignalIsNoExit) {
  const auto ran = RunShellScript("kill -KILL $$");
  EXPECT_TRUE(std::holds_alternative<Signalled>(ran.end)) << Describe(ran.end);
  EXPECT_THAT(ran, Not(ExitedWithCode(0)));
}

// Ending a child for its time asks it first, and a child that then exits 0 is
// still one that ran out of time.
TEST(ChildProcess, RunningOutOfTimeIsNoExit) {
  const auto ran =
      RunShellScript("trap 'exit 0' TERM; sleep 30 & wait", {}, 1s);
  EXPECT_TRUE(std::holds_alternative<TimedOut>(ran.end)) << Describe(ran.end);
  EXPECT_THAT(ran, Not(ExitedWithCode(0)));
}

// A child waited on for a text is ended once it has written all of it, however
// its writes split it, and one that then exits 0 still did not end by itself.
TEST(ChildProcess, AChildIsEndedOnceItWritesWhatIsAwaited) {
  const std::optional<std::filesystem::path> sh = FindOnPath("sh");
  ASSERT_TRUE(sh.has_value());
  const std::vector<std::string> args = {
      "-c",
      "trap 'exit 0' TERM; printf rea >&2; sleep 0.2; echo dy >&2; "
      "sleep 30 & wait"};
  const auto ran = RunChildProcessUntilItWrites(*sh, args, "ready");
  const auto* stopped = std::get_if<StoppedOnCue>(&ran.end);
  ASSERT_NE(stopped, nullptr) << Describe(ran.end);
  ASSERT_TRUE(stopped->ended.has_value()) << Describe(ran.end);
  const auto* exited = std::get_if<Exited>(&*stopped->ended);
  ASSERT_NE(exited, nullptr) << Describe(ran.end);
  EXPECT_EQ(exited->code, 0);
  EXPECT_THAT(ran, Not(ExitedWithCode(0)));
  EXPECT_EQ(ran.stderr_text, "ready\n");
}

// A child asked to end that does not is killed once its delay has passed, and
// says so, so a test can tell a program that ended when asked from one that
// had to be ended by force: one that ignores the request, and one that never
// takes it, standing stopped while it is asked again.
TEST(ChildProcess, AChildThatDoesNotEndWhenAskedIsKilled) {
  const std::optional<std::filesystem::path> sh = FindOnPath("sh");
  ASSERT_TRUE(sh.has_value());
  const std::vector<std::string> ignoring = {
      "-c", "trap '' TERM; echo ready >&2; sleep 30"};
  const auto ignored = RunChildProcessUntilItWrites(*sh, ignoring, "ready");
  const auto* stopped = std::get_if<StoppedOnCue>(&ignored.end);
  ASSERT_NE(stopped, nullptr) << Describe(ignored.end);
  EXPECT_FALSE(stopped->ended.has_value()) << Describe(ignored.end);

  const std::vector<std::string> standing_stopped = {
      "-c", "(sleep 0.2; echo ready >&2) & kill -STOP $$; wait"};
  const auto never_taken = RunChildProcessUntilItWrites(
      *sh, standing_stopped, "ready", std::nullopt,
      {.signal = SIGTERM, .thread = std::nullopt, .times = 2});
  stopped = std::get_if<StoppedOnCue>(&never_taken.end);
  ASSERT_NE(stopped, nullptr) << Describe(never_taken.end);
  EXPECT_FALSE(stopped->ended.has_value()) << Describe(never_taken.end);
}

// A request naming a thread the child does not have cannot be made, and the
// child is not judged by an end nobody asked of it.
TEST(ChildProcess, ARequestToAThreadTheChildLacksCannotBeMade) {
  const std::optional<std::filesystem::path> sh = FindOnPath("sh");
  ASSERT_TRUE(sh.has_value());
  const std::vector<std::string> args = {"-c", "echo ready >&2; sleep 30"};
  const auto ran = RunChildProcessUntilItWrites(
      *sh, args, "ready", std::nullopt,
      {.signal = SIGTERM, .thread = "no such thread", .times = 1});
  EXPECT_TRUE(std::holds_alternative<CouldNotRun>(ran.end))
      << Describe(ran.end);
}

// What a child writes once it has ended by itself -- here, through what it left
// running -- ends nothing, so the child is judged by its own end.
TEST(ChildProcess, ACueWrittenAfterTheChildEndedEndsNothing) {
  const std::optional<std::filesystem::path> sh = FindOnPath("sh");
  ASSERT_TRUE(sh.has_value());
  const std::vector<std::string> args = {
      "-c", "(sleep 2; echo ready >&2) & exit 3"};
  const auto ran = RunChildProcessUntilItWrites(*sh, args, "ready");
  EXPECT_THAT(ran, ExitedWithCode(3)) << Describe(ran.end);
}

// A child given no time of its own is ended before the runner would end the
// test, so the test is the one that reports it, and the ending says it was the
// test's time that ran out rather than the child's.
TEST(ChildProcess, AChildEndsBeforeItsTest) {
  const char* stated = std::getenv("TEST_TIMEOUT");
  const std::string kept = stated == nullptr ? "" : stated;
  ASSERT_EQ(setenv("TEST_TIMEOUT", "16", 1), 0);
  const auto ran = RunShellScript("sleep 30");
  if (stated == nullptr) {
    unsetenv("TEST_TIMEOUT");
  } else {
    setenv("TEST_TIMEOUT", kept.c_str(), 1);
  }
  EXPECT_TRUE(std::holds_alternative<TestTimedOut>(ran.end))
      << Describe(ran.end);
}

// A case given a time in all hands each command what is left of it, so a
// command started once the time is spent is ended at once, and a case given
// no time hands none on.
TEST(ChildProcess, ACommandIsGivenWhatIsLeftOfItsCasesTime) {
  EXPECT_EQ(TimeLeft(std::nullopt), std::nullopt);
  const auto spent = std::chrono::steady_clock::now() - 1s;
  EXPECT_EQ(TimeLeft(spent), 0s);
  const auto ran = RunShellScript("sleep 30", {}, TimeLeft(spent));
  EXPECT_TRUE(std::holds_alternative<TimedOut>(ran.end)) << Describe(ran.end);
  EXPECT_EQ(TimeLeft(std::chrono::steady_clock::now() + 90s), 90s);
}

// A machine with no directory for temporary files is a setup that failed,
// said as such, and never an exception escaping the run.
TEST(ScratchDirectory, IsRefusedWhereNoTemporaryDirectoryExists) {
  const char* stated = std::getenv("TMPDIR");
  const std::string kept = stated == nullptr ? "" : stated;
  ASSERT_EQ(setenv("TMPDIR", "/nonexistent/conformance-test", 1), 0);
  const auto made = MakeScratchDir();
  if (stated == nullptr) {
    unsetenv("TMPDIR");
  } else {
    setenv("TMPDIR", kept.c_str(), 1);
  }
  EXPECT_FALSE(made.has_value());
}

}  // namespace

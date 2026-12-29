#include "lyra/runtime/diagnostic.hpp"

#include <array>
#include <exception>
#include <format>
#include <gtest/gtest.h>
#include <stdexcept>
#include <string>
#include <string_view>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/file_table.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/value/byte_string.hpp"
#include "lyra/value/string.hpp"
#include "tests/base/written_at.hpp"

namespace {

using lyra::BugReportRequest;
using lyra::InternalError;
using lyra::base::DiagMessage;
using lyra::base::kNoSourceLocation;
using lyra::base::SourceLocationScope;
using lyra::runtime::DiagnosticDispatcher;
using lyra::runtime::FileTable;
using lyra::runtime::Severity;
using lyra::test::kWrittenAt;
using lyra::value::ByteString;
using lyra::value::String;

TEST(DiagnosticDispatcherTest, AReportUnderNoBindingIsAFailureOfTheTool) {
  FileTable files;
  DiagnosticDispatcher diagnostic(files);
  EXPECT_THROW(
      diagnostic.Report(Severity::kWarning, DiagMessage("a warning")),
      InternalError);
}

TEST(DiagnosticDispatcherTest, AReportIsPlacedWhereTheScopeBound) {
  testing::internal::CaptureStderr();
  {
    FileTable files;
    DiagnosticDispatcher diagnostic(files);
    const SourceLocationScope bound(kWrittenAt);
    diagnostic.Report(Severity::kWarning, DiagMessage("a warning"));
  }
  EXPECT_EQ(
      testing::internal::GetCapturedStderr(),
      "test.sv:1:1: warning: a warning\n");
}

TEST(
    DiagnosticDispatcherTest,
    AReportStatingNoLocationReadsNoPlaceWhateverIsBound) {
  testing::internal::CaptureStderr();
  {
    FileTable files;
    DiagnosticDispatcher diagnostic(files);
    const SourceLocationScope bound(kWrittenAt);
    diagnostic.Report(
        kNoSourceLocation, Severity::kWarning, DiagMessage("a warning"));
  }
  EXPECT_EQ(testing::internal::GetCapturedStderr(), "warning: a warning\n");
}

// The standard asks for a report each time an operation meets its condition
// (LRM 7.8.6, 7.10.5) and each time a severity task is called (LRM 20.10), so
// one place reached many times reports each time.
TEST(DiagnosticDispatcherTest, EveryReportFromOnePlaceIsWritten) {
  constexpr int kReports = 12;
  testing::internal::CaptureStderr();
  {
    FileTable files;
    DiagnosticDispatcher diagnostic(files);
    const SourceLocationScope bound(kWrittenAt);
    for (int i = 0; i < kReports; ++i) {
      diagnostic.Report(Severity::kWarning, DiagMessage("a warning"));
      diagnostic.EmitError(ByteString{"an error"}, String("Test"), kWrittenAt);
    }
  }
  std::string expected;
  for (int i = 0; i < kReports; ++i) {
    expected += "test.sv:1:1: warning: a warning\n";
    expected += "test.sv:1:1: error: an error\n";
  }
  EXPECT_EQ(testing::internal::GetCapturedStderr(), expected);
}

// Under a repeat limit a warning of the tool's is written as many times as the
// limit says, the last of them says it is not shown again, and the end says how
// many were not shown from how many places. Two texts at one place are two
// warnings. An error, a warning about no place, and a severity task the design
// calls are each written every time.
TEST(DiagnosticDispatcherTest, AWarningPastTheRepeatLimitIsCountedNotShown) {
  constexpr int kReports = 5;
  testing::internal::CaptureStderr();
  {
    FileTable files;
    DiagnosticDispatcher diagnostic(files, 2);
    const SourceLocationScope bound(kWrittenAt);
    for (int i = 0; i < kReports; ++i) {
      diagnostic.Report(Severity::kWarning, DiagMessage("a warning"));
      diagnostic.Report(Severity::kError, DiagMessage("an error"));
      diagnostic.Report(
          kNoSourceLocation, Severity::kWarning, DiagMessage("a warning"));
      diagnostic.ReportWarning(ByteString{"a library's warning"}, kWrittenAt);
      diagnostic.EmitWarning(
          ByteString{"a design's warning"}, String("Test"), kWrittenAt);
    }
    diagnostic.ReportWarningsNotShown();
  }
  // The `i`th of a limited warning's occurrences, as the reader sees it.
  const auto limited = [](int i, std::string_view shown) -> std::string {
    if (i == 0) {
      return std::string(shown);
    }
    if (i == 1) {
      return std::format("{}note: this warning is not shown again\n", shown);
    }
    return "";
  };
  std::string expected;
  for (int i = 0; i < kReports; ++i) {
    expected += limited(i, "test.sv:1:1: warning: a warning\n");
    expected += "test.sv:1:1: error: an error\n";
    expected += "warning: a warning\n";
    expected += limited(i, "test.sv:1:1: warning: a library's warning\n");
    expected += "test.sv:1:1: warning: a design's warning\n";
  }
  expected += "note: 6 warnings repeated at 2 places were not shown\n";
  EXPECT_EQ(testing::internal::GetCapturedStderr(), expected);
}

// A failure of the tool itself during a run says it is one, where the
// statement it was raised under is written -- else where the running procedure
// is, here none -- when it happened, and that it is to be reported. What the
// raise kept is what is reported: by the landing, every binding has unwound.
TEST(DiagnosticDispatcherTest, AFailureOfTheToolSaysWhereAndWhenItWasRaised) {
  std::exception_ptr under_a_statement;
  {
    const SourceLocationScope bound(kWrittenAt);
    under_a_statement =
        std::make_exception_ptr(InternalError("a broken invariant"));
  }
  const std::string request = std::format("{}\n", BugReportRequest());
  struct Raised {
    std::exception_ptr raised;
    std::string expected;
  };
  const std::array cases{
      Raised{
          .raised = under_a_statement,
          .expected = "test.sv:1:1: error: internal error: a broken invariant\n"
                      "note: at time 0ns\n" +
                      request},
      Raised{
          .raised =
              std::make_exception_ptr(InternalError("a broken invariant")),
          .expected = "error: internal error: a broken invariant\n"
                      "note: at time 0ns\n" +
                      request},
      Raised{
          .raised = std::make_exception_ptr(std::out_of_range("past the end")),
          .expected = "error: internal error: an exception nothing handles "
                      "(past the end)\n"
                      "note: at time 0ns\n" +
                      request},
  };
  for (const auto& [raised, expected] : cases) {
    testing::internal::CaptureStderr();
    {
      lyra::runtime::Runtime run;
      lyra::runtime::ReportRaisedError(run, raised);
    }
    EXPECT_EQ(testing::internal::GetCapturedStderr(), expected);
  }
}

}  // namespace

#include "lyra/runtime/diagnostic.hpp"

#include <array>
#include <exception>
#include <format>
#include <gtest/gtest.h>
#include <stdexcept>
#include <string>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/file_table.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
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

// LRM 20.10: each call of a severity task generates its report, so a call
// reached many times reports each time.
TEST(DiagnosticDispatcherTest, EveryReportFromOnePlaceIsWritten) {
  constexpr int kReports = 12;
  testing::internal::CaptureStderr();
  {
    FileTable files;
    DiagnosticDispatcher diagnostic(files);
    const SourceLocationScope bound(kWrittenAt);
    for (int i = 0; i < kReports; ++i) {
      diagnostic.Report(Severity::kError, DiagMessage("an error"));
    }
  }
  std::string expected;
  for (int i = 0; i < kReports; ++i) {
    expected += "test.sv:1:1: error: an error\n";
  }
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
                      "note: at time 0\n" +
                      request},
      Raised{
          .raised =
              std::make_exception_ptr(InternalError("a broken invariant")),
          .expected = "error: internal error: a broken invariant\n"
                      "note: at time 0\n" +
                      request},
      Raised{
          .raised = std::make_exception_ptr(std::out_of_range("past the end")),
          .expected = "error: internal error: an exception nothing handles "
                      "(past the end)\n"
                      "note: at time 0\n" +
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

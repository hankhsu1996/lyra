// A run tells its reader of the front end's messages and of Lyra's in one form
// and one account: each at its place, counted as it was told, and no more
// errors than the reader asked for. What the options of a command line make of
// a message is asked of the command line itself; here the front end's engine is
// set by hand, for what no design brings about on request.

#include "lyra/frontend/reporter.hpp"

#include <exception>
#include <gtest/gtest.h>
#include <string>
#include <string_view>
#include <utility>

#include <slang/driver/Driver.h>
#include <slang/text/SourceLocation.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/render.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"

namespace {

using lyra::diag::DiagCode;
using lyra::diag::DiagnosticSink;
using lyra::frontend::Reporter;

constexpr std::string_view kStopped =
    "fatal error: too many errors emitted, stopping now [--error-limit=]\n";

auto Gap(int which) -> lyra::diag::Diagnostic {
  return lyra::diag::Make(
      DiagCode::kUnsupportedStatementForm, "form {} is not yet supported",
      which);
}

auto Warning() -> lyra::diag::Diagnostic {
  return lyra::diag::Make(
      DiagCode::kWarningUwirePortNotMerged, "the nets are not merged");
}

auto RunSinkFor(Reporter& report) -> DiagnosticSink {
  return DiagnosticSink([&report](const DiagnosticSink::Entry& entry) {
    return report.Show(entry);
  });
}

// The places a design's text has, and the numbering a lowering gave them.
struct Places {
  explicit Places(slang::driver::Driver& driver) {
    const slang::BufferID text =
        driver.sourceManager.assignText("t.sv", "module Top;\n  int a;\n").id;
    const auto entered = numbering.Enter(
        lyra::frontend::PointSpanOf(slang::SourceLocation(text, 7)));
    declared = entered.declared_at;
    variable = numbering.Intern(
        entered.owner, lyra::frontend::SpanOf(
                           slang::SourceRange{
                               slang::SourceLocation(text, 14),
                               slang::SourceLocation(text, 19)}));
  }

  lyra::source::SpanTableBuilder numbering;
  lyra::source::SpanId declared;
  lyra::source::SpanId variable;
};

// Each message stands at its place, one about no place opens with its word, and
// a note follows the message it is on wherever it stands.
TEST(Reporter, AMessageIsShownAtItsPlaceWithItsNotesAfterIt) {
  slang::driver::Driver driver;
  Reporter report(driver);
  Places places(driver);
  report(
      places.numbering.Table(),
      lyra::diag::Make(
          places.variable, DiagCode::kUnsupportedTypeKind,
          "this type is not yet supported")
          .WithNote(places.declared, "declared here")
          .WithNote("nothing to point at"));
  const std::string& text = report.Shown().text;
  const auto said =
      text.find("t.sv:2:3: error: this type is not yet supported\n");
  const auto declared = text.find("t.sv:1:8: note: declared here\n");
  const auto nowhere = text.find("\nnote: nothing to point at\n");
  EXPECT_NE(said, std::string::npos) << text;
  EXPECT_NE(declared, std::string::npos) << text;
  EXPECT_NE(nowhere, std::string::npos) << text;
  EXPECT_LT(said, declared);
  EXPECT_LT(declared, nowhere);
  EXPECT_EQ(report.Shown().counts.errors, 1U);
  EXPECT_EQ(report.Shown().counts.warnings, 0U);

  slang::driver::Driver other;
  Reporter without_place(other);
  without_place(
      lyra::diag::Make(DiagCode::kHostNoInputFiles, "no input files"));
  EXPECT_EQ(without_place.Shown().text, "error: no input files\n");
}

// The exception carries the invariant that was violated and the fact that it is
// a bug; saying it is an internal error is the report's, once, at a place or at
// none. The request to report it follows the count.
TEST(Reporter, AnInternalErrorSaysSoOnce) {
  slang::driver::Driver driver;
  Reporter report(driver);
  Places places(driver);
  report(
      lyra::diag::InternalFailure(
          lyra::InternalError("llvm codegen: no runtime domain")));
  EXPECT_EQ(
      report.Shown().text,
      "error: internal error: llvm codegen: no runtime domain\n");
  try {
    const lyra::diag::FailureContext at_variable(places.variable);
    throw lyra::InternalError("an invariant broke");
  } catch (const std::exception& failure) {
    report(places.numbering.Table(), lyra::diag::InternalFailure(failure));
  }
  EXPECT_TRUE(report.Shown().text.contains(
      "t.sv:2:3: error: internal error: an invariant broke\n"))
      << report.Shown().text;
  EXPECT_EQ(
      lyra::diag::RenderSummary(report.Shown().counts),
      "2 errors generated.\n"
      "note: this is a bug in Lyra; report it at "
      "https://github.com/hankhsu1996/lyra/issues\n");
}

// A reader is shown as many errors as they asked for, in the order the errors
// arrive; past that nothing of the design is told, a warning included, and the
// account says it stopped. The count is of what was shown.
TEST(Reporter, AsManyErrorsAreShownAsTheReaderAskedFor) {
  slang::driver::Driver driver;
  Reporter report(driver);
  driver.diagEngine.setErrorLimit(2);
  DiagnosticSink run = RunSinkFor(report);
  DiagnosticSink unit;
  unit.Report(Gap(1));
  unit.Report(Gap(2));
  unit.Report(Warning());
  run.Report(Gap(0));
  EXPECT_FALSE(run.TooManyErrors());
  run.Merge(std::move(unit));
  EXPECT_TRUE(run.TooManyErrors());
  EXPECT_EQ(
      report.Shown().text,
      "error: form 0 is not yet supported\n"
      "error: form 1 is not yet supported\n" +
          std::string(kStopped));
  EXPECT_EQ(report.Shown().counts.errors, 2U);
  EXPECT_EQ(report.Shown().counts.warnings, 0U);
}

// The compiler's own failure is not the reader's to bound, so it is shown past
// the limit, after the account said it stopped, and the run still says it was a
// bug.
TEST(Reporter, TheCompilersOwnFailureIsShownPastTheLimit) {
  slang::driver::Driver driver;
  Reporter report(driver);
  driver.diagEngine.setErrorLimit(1);
  DiagnosticSink run = RunSinkFor(report);
  run.Report(Gap(0));
  run.Report(Gap(1));
  run.Report(
      lyra::diag::InternalFailure(lyra::InternalError("an invariant broke")));
  EXPECT_EQ(
      report.Shown().text, "error: form 0 is not yet supported\n" +
                               std::string(kStopped) +
                               "error: internal error: an invariant broke\n");
  EXPECT_TRUE(report.Shown().counts.internal_errors);
  EXPECT_EQ(report.Shown().counts.errors, 2U);
}

// What an earlier run was told is part of what this one is, text and count.
TEST(Reporter, WhatAnEarlierRunWasToldIsShownAgainAndCounted) {
  slang::driver::Driver first;
  Reporter earlier(first);
  earlier(Warning());
  slang::driver::Driver second;
  Reporter report(second);
  report.ShowAgain(earlier.Shown());
  report(Gap(0));
  EXPECT_EQ(
      report.Shown().text,
      earlier.Shown().text + "error: form 0 is not yet supported\n");
  EXPECT_EQ(report.Shown().counts.warnings, 1U);
  EXPECT_EQ(report.Shown().counts.errors, 1U);
}

}  // namespace

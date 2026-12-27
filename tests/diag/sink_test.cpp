// What a piece of work reported is kept once however often the work finds it,
// told to whoever reads the run the moment it is kept, and answers whether the
// run may go on by what each message was told as. How a message is shown is no
// part of this.

#include "lyra/diag/sink.hpp"

#include <gtest/gtest.h>
#include <string>
#include <tuple>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/diag/render.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"

namespace {

using lyra::diag::DiagCode;
using lyra::diag::DiagKind;
using lyra::diag::DiagnosticSink;
using lyra::diag::Level;
using lyra::source::Span;

auto Gap(int which) -> lyra::diag::Diagnostic {
  return lyra::diag::Make(
      DiagCode::kUnsupportedStatementForm, "form {} is not yet supported",
      which);
}

auto Warning() -> lyra::diag::Diagnostic {
  return lyra::diag::Make(
      DiagCode::kWarningUwirePortNotMerged, "the nets are not merged");
}

// One text lowered several times -- a block a loop builds once per index, or
// two units each lowering it -- reports one gap each time, so a report the sink
// already holds is not kept again. Each lowering numbers its pieces itself, so
// one report is the same text at the same place whatever number either lowering
// gave the place, and two numbered alike are two reports where they lie apart.
TEST(DiagnosticSink, OneReportAtOnePlaceIsKeptOnce) {
  constexpr Span kStatement{.start = 3, .end = 9};
  constexpr Span kOther{.start = 20, .end = 24};
  const auto gap = [](lyra::source::SpanId at) {
    return lyra::diag::Make(
        at, DiagCode::kUnsupportedStatementForm,
        "this form is not yet supported");
  };

  lyra::source::SpanTableBuilder first_numbering;
  const lyra::source::SpanId first =
      first_numbering.Enter(kStatement).declared_at;
  DiagnosticSink first_unit(first_numbering.Table());
  for (int times = 0; times < 2; ++times) {
    first_unit.Report(gap(first));
  }
  // The same place, met after another, so this lowering numbers it apart from
  // the first.
  lyra::source::SpanTableBuilder second_numbering;
  const lyra::source::OwnerId second_owner =
      second_numbering.Enter(kOther).owner;
  const lyra::source::SpanId second =
      second_numbering.Intern(second_owner, kStatement);
  ASSERT_NE(second, first);
  DiagnosticSink second_unit(second_numbering.Table());
  second_unit.Report(gap(second));
  // Another place, numbered as the first lowering numbered its own.
  lyra::source::SpanTableBuilder third_numbering;
  const lyra::source::SpanId third = third_numbering.Enter(kOther).declared_at;
  ASSERT_EQ(third, first);
  DiagnosticSink third_unit(third_numbering.Table());
  third_unit.Report(gap(third));

  DiagnosticSink run;
  run.Merge(std::move(first_unit));
  run.Merge(std::move(second_unit));
  run.Merge(std::move(third_unit));
  std::vector<Span> places;
  for (const DiagnosticSink::Entry& entry : run.Entries()) {
    places.push_back(entry.SpanOf(entry.diagnostic.span));
  }
  EXPECT_EQ(places, (std::vector<Span>{kStatement, kOther}));
}

// The consumer is told of each message as it is kept, in the order it arrives,
// whether reported here or merged from another; a report already held is told
// to nobody.
TEST(DiagnosticSink, TheConsumerIsToldOfEachMessageAsItIsKept) {
  std::vector<std::string> told;
  DiagnosticSink run([&](const DiagnosticSink::Entry& entry) {
    told.push_back(entry.diagnostic.message);
    return lyra::diag::DefaultLevel(entry.diagnostic.Kind());
  });
  run.Report(Gap(0));
  EXPECT_EQ(told, std::vector<std::string>{"form 0 is not yet supported"});
  run.Report(Gap(0));
  EXPECT_EQ(told.size(), 1U);

  DiagnosticSink unit;
  unit.Report(Warning());
  unit.Report(Gap(1));
  run.Merge(std::move(unit));
  EXPECT_EQ(
      told, (std::vector<std::string>{
                "form 0 is not yet supported", "the nets are not merged",
                "form 1 is not yet supported"}));
}

// Whether a run may go on is what its messages were told as and not what their
// codes say: a warning made an error stops it, and a message told to nobody
// does not, though the work that raised it still has it.
TEST(DiagnosticSink, WhatAMessageWasToldAsDecidesWhetherItIsAnError) {
  const auto told_as = [](Level level) {
    return DiagnosticSink(
        [level](const DiagnosticSink::Entry&) { return level; });
  };
  DiagnosticSink ignored = told_as(Level::kIgnored);
  ignored.Report(Warning());
  EXPECT_FALSE(ignored.HasErrors());
  EXPECT_EQ(ignored.Entries().size(), 1U);

  DiagnosticSink warned = told_as(Level::kWarning);
  warned.Report(Warning());
  EXPECT_FALSE(warned.HasErrors());

  DiagnosticSink raised = told_as(Level::kError);
  raised.Report(Warning());
  EXPECT_TRUE(raised.HasErrors());
  EXPECT_FALSE(raised.TooManyErrors());

  DiagnosticSink stopped = told_as(Level::kFatal);
  stopped.Report(Gap(0));
  EXPECT_TRUE(stopped.HasErrors());
  EXPECT_TRUE(stopped.TooManyErrors());

  // One nobody reads as it goes has only the codes to say.
  DiagnosticSink unit;
  unit.Report(Warning());
  EXPECT_FALSE(unit.HasErrors());
  unit.Report(Gap(0));
  EXPECT_TRUE(unit.HasErrors());
}

// A piece of a numbering means something only beside that numbering's spans,
// so one kept without them has been carried past them, which is this
// compiler's defect and never a message to show at no span.
TEST(DiagnosticSink, APieceReachingNoSpansIsTheCompilersDefect) {
  lyra::source::SpanTableBuilder numbering;
  const lyra::source::SpanId numbered =
      numbering.Enter(Span{.start = 3, .end = 9}).declared_at;
  const DiagnosticSink::Entry entry{
      .spans = nullptr,
      .diagnostic = lyra::diag::Make(
          numbered, DiagCode::kUnsupportedStatementForm,
          "this form is not yet supported")};
  EXPECT_THROW(
      std::ignore = entry.SpanOf(entry.diagnostic.span), lyra::InternalError);
}

TEST(DiagCode, TheKindOfAMessageIsItsCodes) {
  using lyra::diag::Make;

  EXPECT_EQ(
      Make(DiagCode::kUnsupportedTypeKind, "x").Kind(), DiagKind::kUnsupported);
  EXPECT_EQ(
      Make(DiagCode::kErrorTopLevelPortMustBeConnected, "x").Kind(),
      DiagKind::kError);
  EXPECT_EQ(Make(DiagCode::kHostIoError, "x").Kind(), DiagKind::kHostError);
  EXPECT_EQ(Warning().Kind(), DiagKind::kWarning);
}

// A reader turns a warning off or makes it an error by its name, so a warning
// has one, and a message whose level is not the reader's to set has none.
TEST(DiagCode, EveryWarningAndNothingElseHasAName) {
  for (const DiagCode code : lyra::diag::EveryDiagCode()) {
    const lyra::diag::DiagCodeInfo& info = lyra::diag::Info(code);
    EXPECT_EQ(info.kind == DiagKind::kWarning, !info.option.empty())
        << std::to_underlying(code);
  }
}

TEST(RenderSummary, TheCountIsOfWarningsAndErrors) {
  using lyra::diag::RenderSummary;
  EXPECT_EQ(RenderSummary({}), "");
  EXPECT_EQ(RenderSummary({.errors = 1}), "1 error generated.\n");
  EXPECT_EQ(RenderSummary({.warnings = 2}), "2 warnings generated.\n");
  EXPECT_EQ(
      RenderSummary({.errors = 2, .warnings = 1}),
      "1 warning and 2 errors generated.\n");
}

}  // namespace

#include "lyra/diag/render.hpp"

#include <exception>
#include <format>
#include <gtest/gtest.h>
#include <memory>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/diagnostic_renderer.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"

namespace {

using lyra::diag::DiagCode;
using lyra::diag::DiagKind;
using lyra::source::Span;

// Stands for whatever read the source, and shows a message by writing down
// everything it was asked to show.
class RecordingRenderer final : public lyra::diag::DiagnosticRenderer {
 public:
  [[nodiscard]] auto EmitDiagnostic(
      DiagKind kind, Span span, std::string_view message) const
      -> std::string override {
    return std::format(
        "{} at {}..{}: {}\n", NameOf(kind), span.start, span.end, message);
  }

 private:
  static auto NameOf(DiagKind kind) -> std::string_view {
    switch (kind) {
      case DiagKind::kError:
        return "error";
      case DiagKind::kUnsupported:
        return "unsupported";
      case DiagKind::kHostError:
        return "host error";
      case DiagKind::kInternalError:
        return "internal error";
      case DiagKind::kWarning:
        return "warning";
      case DiagKind::kNote:
        return "note";
    }
    std::unreachable();
  }
};

auto Shown(
    std::shared_ptr<const lyra::source::SpanTable> spans,
    lyra::diag::Diagnostic raised) -> std::string {
  const RecordingRenderer renderer;
  return lyra::diag::RenderDiagnostic(
      lyra::diag::DiagnosticSink::Entry{
          .spans = std::move(spans), .diagnostic = std::move(raised)},
      renderer);
}

// Everything `sink` kept, in the order it kept it, then what closes the
// account.
auto Shown(const lyra::diag::DiagnosticSink& sink) -> std::string {
  const RecordingRenderer renderer;
  std::string shown;
  for (const lyra::diag::DiagnosticSink::Entry& entry : sink.Entries()) {
    shown += lyra::diag::RenderDiagnostic(entry, renderer);
  }
  return shown + lyra::diag::RenderSummary(sink);
}

// Every message is handed over whole to whatever read the source: its kind,
// the span each of its pieces lies at, and what it says. One about no piece is
// handed over the same way, as one about the span that is none, and a note
// follows the message it is on.
TEST(DiagRender, EveryMessageIsShownByWhateverReadTheSource) {
  lyra::source::SpanTableBuilder numbering;
  const lyra::source::EnteredOwner declaration =
      numbering.Enter(Span{.start = 7, .end = 7});
  const lyra::source::SpanId statement =
      numbering.Intern(declaration.owner, Span{.start = 41, .end = 52});
  EXPECT_EQ(
      Shown(
          numbering.Table(),
          lyra::diag::Make(
              statement, DiagCode::kUnsupportedTypeKind,
              "this type is not yet supported")
              .WithNote(declaration.declared_at, "declared here")
              .WithNote("nothing to point at")),
      "unsupported at 41..52: this type is not yet supported\n"
      "note at 7..7: declared here\n"
      "note at 0..0: nothing to point at\n");

  EXPECT_EQ(
      Shown(
          nullptr,
          lyra::diag::Make(DiagCode::kHostNoInputFiles, "no input files")),
      "host error at 0..0: no input files\n");
}

// The exception carries the invariant that was violated and the fact that it is
// a bug; saying it is an internal error belongs to whichever surface reports
// it, once, at a span or at none. The request to report it follows the count.
TEST(DiagRender, AnInternalErrorSaysSoOnce) {
  lyra::source::SpanTableBuilder numbering;
  const lyra::source::SpanId statement =
      numbering.Enter(Span{.start = 3, .end = 9}).declared_at;
  lyra::diag::DiagnosticSink sink(numbering.Table());
  sink.Report(
      lyra::diag::InternalFailure(
          lyra::InternalError("llvm codegen: no runtime domain")));
  try {
    const lyra::diag::FailureContext at_statement(statement);
    throw lyra::InternalError("an invariant broke");
  } catch (const std::exception& failure) {
    sink.Report(lyra::diag::InternalFailure(failure));
  }
  EXPECT_EQ(
      Shown(sink),
      "internal error at 0..0: internal error: llvm codegen: no runtime "
      "domain\n"
      "internal error at 3..9: internal error: an invariant broke\n"
      "2 errors generated.\n"
      "note: this is a bug in Lyra; report it at "
      "https://github.com/hankhsu1996/lyra/issues\n");
}

TEST(DiagRender, SinkSummaryAggregatesCounts) {
  lyra::diag::DiagnosticSink sink;
  sink.Report(
      lyra::diag::Make(
          DiagCode::kUnsupportedStatementForm,
          "feature A is not yet supported"));
  sink.Report(lyra::diag::Make(DiagCode::kHostIoError, "cannot read 'foo.sv'"));
  sink.Report(lyra::diag::Make(DiagCode::kWarningPedantic, "pedantic"));

  EXPECT_TRUE(Shown(sink).ends_with("1 warning and 2 errors generated.\n"));
  EXPECT_TRUE(sink.HasErrors());
}

// A sink keeps as many errors as its reader asked to see, in the order they
// arrive, whether reported to it or merged from another; past that it keeps
// nothing, a warning included, and says it stopped. The count is of what was
// shown. Asking for no limit keeps them all.
TEST(DiagRender, ASinkKeepsAsManyErrorsAsItsReaderAsked) {
  const auto error = [](int which) {
    return lyra::diag::Make(
        DiagCode::kUnsupportedStatementForm, "form {} is not yet supported",
        which);
  };
  lyra::diag::DiagnosticSink unit;
  unit.Report(lyra::diag::Make(DiagCode::kWarningPedantic, "pedantic"));
  unit.Report(error(1));
  unit.Report(error(2));
  unit.Report(error(3));

  lyra::diag::DiagnosticSink limited(2U);
  limited.Report(error(0));
  limited.Merge(std::move(unit));
  limited.Report(lyra::diag::Make(DiagCode::kWarningPedantic, "pedantic"));
  EXPECT_TRUE(limited.TooManyErrors());
  EXPECT_EQ(
      Shown(limited),
      "unsupported at 0..0: form 0 is not yet supported\n"
      "warning at 0..0: pedantic\n"
      "unsupported at 0..0: form 1 is not yet supported\n"
      "error at 0..0: too many errors emitted, stopping now\n"
      "note at 0..0: give '--error-limit 0' to show every error\n"
      "1 warning and 2 errors generated.\n");

  lyra::diag::DiagnosticSink unlimited(0U);
  for (const int which : {0, 1, 2}) {
    unlimited.Report(error(which));
  }
  EXPECT_FALSE(unlimited.TooManyErrors());
  EXPECT_TRUE(Shown(unlimited).ends_with("3 errors generated.\n"));

  // The compiler's own failure is not the reader's to bound, so it is kept
  // past the limit, after the sink said it stopped, and the run still says it
  // was a bug.
  lyra::diag::DiagnosticSink closed(1U);
  closed.Report(error(0));
  closed.Report(error(1));
  closed.Report(
      lyra::diag::InternalFailure(lyra::InternalError("an invariant broke")));
  EXPECT_TRUE(closed.HasInternalErrors());
  EXPECT_EQ(
      Shown(closed),
      "unsupported at 0..0: form 0 is not yet supported\n"
      "error at 0..0: too many errors emitted, stopping now\n"
      "note at 0..0: give '--error-limit 0' to show every error\n"
      "internal error at 0..0: internal error: an invariant broke\n"
      "2 errors generated.\n"
      "note: this is a bug in Lyra; report it at "
      "https://github.com/hankhsu1996/lyra/issues\n");
}

// One text lowered several times -- a block a loop builds once per index, or
// two units each lowering it -- reports one gap each time, so a report the sink
// already holds is not kept again, and the count is of distinct reports. Each
// lowering numbers its pieces itself, so one report is the same text at the
// same place whatever number either lowering gave the place, and two numbered
// alike are two reports where they lie apart.
TEST(DiagRender, ASinkKeepsOneReportAtOnePlaceOnce) {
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
  lyra::diag::DiagnosticSink first_unit(first_numbering.Table());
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
  lyra::diag::DiagnosticSink second_unit(second_numbering.Table());
  second_unit.Report(gap(second));
  // Another place, numbered as the first lowering numbered its own.
  lyra::source::SpanTableBuilder third_numbering;
  const lyra::source::SpanId third = third_numbering.Enter(kOther).declared_at;
  ASSERT_EQ(third, first);
  lyra::diag::DiagnosticSink third_unit(third_numbering.Table());
  third_unit.Report(gap(third));

  lyra::diag::DiagnosticSink run(0U);
  run.Merge(std::move(first_unit));
  run.Merge(std::move(second_unit));
  run.Merge(std::move(third_unit));
  EXPECT_EQ(
      Shown(run),
      "unsupported at 3..9: this form is not yet supported\n"
      "unsupported at 20..24: this form is not yet supported\n"
      "2 errors generated.\n");
}

// A run's sink tells its consumer of each message the moment it keeps it, the
// one saying it stopped at the limit included. What it does not keep, a report
// it already holds or one past the limit, is told to nobody.
TEST(DiagRender, ASinkTellsItsConsumerOfEachMessageAsItKeepsIt) {
  const auto error = [](int which) {
    return lyra::diag::Make(
        DiagCode::kUnsupportedStatementForm, "form {} is not yet supported",
        which);
  };
  std::vector<std::string> told;
  lyra::diag::DiagnosticSink run(
      2U, [&](const lyra::diag::DiagnosticSink::Entry& entry) {
        told.push_back(entry.diagnostic.message);
      });
  run.Report(error(0));
  EXPECT_EQ(told, std::vector<std::string>{"form 0 is not yet supported"});
  run.Report(error(0));
  EXPECT_EQ(told.size(), 1U);

  lyra::diag::DiagnosticSink unit;
  unit.Report(lyra::diag::Make(DiagCode::kWarningPedantic, "pedantic"));
  unit.Report(error(1));
  unit.Report(error(2));
  run.Merge(std::move(unit));
  const std::vector<std::string> expected = {
      "form 0 is not yet supported", "pedantic", "form 1 is not yet supported",
      "too many errors emitted, stopping now"};
  EXPECT_EQ(told, expected);
  EXPECT_TRUE(run.TooManyErrors());
}

// A piece of a numbering means something only beside that numbering's spans,
// so one kept without them has been carried past them, which is this
// compiler's defect and never a message to show at no span.
TEST(DiagRender, APieceReachingNoSpansIsTheCompilersDefect) {
  lyra::source::SpanTableBuilder numbering;
  const lyra::source::SpanId numbered =
      numbering.Enter(Span{.start = 3, .end = 9}).declared_at;
  lyra::diag::DiagnosticSink run;
  run.Report(
      lyra::diag::Make(
          numbered, DiagCode::kUnsupportedStatementForm,
          "this form is not yet supported"));
  EXPECT_THROW(std::ignore = Shown(run), lyra::InternalError);
}

TEST(DiagRender, SinkEmptyHasNoSummary) {
  EXPECT_EQ(Shown(lyra::diag::DiagnosticSink{}), "");
}

TEST(DiagRender, KindDerivesFromCode) {
  using lyra::diag::Make;

  EXPECT_EQ(
      Make(DiagCode::kUnsupportedTypeKind, "x").Kind(), DiagKind::kUnsupported);
  EXPECT_EQ(
      Make(DiagCode::kErrorTopLevelPortMustBeConnected, "x").Kind(),
      DiagKind::kError);
  EXPECT_EQ(Make(DiagCode::kHostIoError, "x").Kind(), DiagKind::kHostError);
  EXPECT_EQ(Make(DiagCode::kWarningPedantic, "x").Kind(), DiagKind::kWarning);
}

}  // namespace

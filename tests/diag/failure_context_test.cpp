// A failure of the compiler's own is raised far below whatever was walking the
// design, so what locates it is what the walk said on the way down. These hold
// that account to what a reader needs of it: one line, standing at the
// innermost span the work named and carrying every name it gave, from the
// thread the exception left them on, and nothing from work that finished or
// from a failure somebody already handled.

#include "lyra/diag/failure_context.hpp"

#include <cstdint>
#include <exception>
#include <future>
#include <gtest/gtest.h>
#include <string>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/source/span_id.hpp"

namespace {

using lyra::diag::FailureContext;
using lyra::source::SpanId;

// A piece of a function's code, as a lowering past the front end names it.
constexpr auto Piece(std::uint32_t piece) -> SpanId {
  return SpanId{.owner = {.value = 0}, .local_id = {.value = piece}};
}

// The function's body itself.
constexpr SpanId kBody = Piece(0);

void Break() {
  throw lyra::InternalError("an invariant broke");
}

TEST(FailureContext, AFailureStandsAtTheInnermostSpanAndCarriesEveryName) {
  try {
    const auto unit = FailureContext::InUnit("Top");
    const auto pass = FailureContext::InPass("Rewrite");
    const auto function = FailureContext::InFunction("f", kBody);
    const FailureContext statement(Piece(1));
    const FailureContext operand(Piece(2));
    Break();
    FAIL() << "the break did not throw";
  } catch (const std::exception& failure) {
    const lyra::diag::Diagnostic report = lyra::diag::InternalFailure(failure);
    EXPECT_EQ(report.Kind(), lyra::diag::DiagKind::kInternalError);
    EXPECT_EQ(report.span, Piece(2));
    EXPECT_EQ(
        report.message,
        "an invariant broke (in function 'f', in pass 'Rewrite', in unit "
        "'Top')");
    EXPECT_TRUE(report.notes.empty());
  }
}

TEST(FailureContext, AFailureInAFunctionOutsideAnySpanStandsWhereItsBodyIs) {
  try {
    const auto unit = FailureContext::InUnit("Top");
    const auto function = FailureContext::InFunction("f", kBody);
    const FailureContext nowhere(SpanId{});
    Break();
    FAIL() << "the break did not throw";
  } catch (const std::exception& failure) {
    const lyra::diag::Diagnostic report = lyra::diag::InternalFailure(failure);
    EXPECT_EQ(report.span, kBody);
    EXPECT_EQ(
        report.message, "an invariant broke (in function 'f', in unit 'Top')");
  }
}

TEST(FailureContext, AFailureOutsideAnySpanStandsNowhere) {
  try {
    const auto function = FailureContext::InFunction("t", SpanId{});
    Break();
  } catch (const std::exception& failure) {
    const lyra::diag::Diagnostic report = lyra::diag::InternalFailure(failure);
    EXPECT_EQ(report.span, SpanId{});
    EXPECT_EQ(report.message, "an invariant broke (in function 't')");
  }
}

TEST(FailureContext, AFailureStandsAtThePieceTheWorkMovedTo) {
  const auto moved_from_one_to = [](SpanId span) {
    try {
      const auto function = FailureContext::InFunction("f", kBody);
      FailureContext operand(Piece(1));
      operand.MoveTo(span);
      Break();
    } catch (const std::exception& failure) {
      return lyra::diag::InternalFailure(failure).span;
    }
    return SpanId{};
  };
  EXPECT_EQ(moved_from_one_to(Piece(2)), Piece(2));
  // The piece left behind is not where work on no source stands.
  EXPECT_EQ(moved_from_one_to(SpanId{}), kBody);
}

TEST(FailureContext, AFailureWithNothingSaidIsTheMessageAlone) {
  try {
    Break();
  } catch (const std::exception& failure) {
    EXPECT_EQ(
        lyra::diag::InternalFailure(failure).message, "an invariant broke");
  }
}

TEST(FailureContext, WorkThatFinishedSaysNothing) {
  try {
    {
      const auto done = FailureContext::InUnit("Finished");
      const FailureContext statement(Piece(1));
    }
    const auto unit = FailureContext::InUnit("Failing");
    Break();
  } catch (const std::exception& failure) {
    const lyra::diag::Diagnostic report = lyra::diag::InternalFailure(failure);
    EXPECT_EQ(report.span, SpanId{});
    EXPECT_EQ(report.message, "an invariant broke (in unit 'Failing')");
  }
}

TEST(FailureContext, ALibraryExceptionIsTheCompilersFailureToo) {
  try {
    const auto unit = FailureContext::InUnit("Top");
    const std::variant<int, std::string> held = 1;
    EXPECT_TRUE(std::get<std::string>(held).empty());
    FAIL() << "reading the alternative not held did not throw";
  } catch (const std::exception& failure) {
    const lyra::diag::Diagnostic report = lyra::diag::InternalFailure(failure);
    EXPECT_EQ(report.Kind(), lyra::diag::DiagKind::kInternalError);
    EXPECT_TRUE(report.message.ends_with("(in unit 'Top')")) << report.message;
  }
}

TEST(FailureContext, AFailureSomethingHandledLeavesNothingForTheNext) {
  // Handled without asking what it had passed through.
  EXPECT_THROW(
      {
        const auto unit = FailureContext::InUnit("Handled");
        const FailureContext statement(Piece(1));
        Break();
      },
      lyra::InternalError);
  try {
    const auto unit = FailureContext::InUnit("Next");
    Break();
  } catch (const std::exception& failure) {
    const lyra::diag::Diagnostic report = lyra::diag::InternalFailure(failure);
    EXPECT_EQ(report.span, SpanId{});
    EXPECT_EQ(report.message, "an invariant broke (in unit 'Next')");
  }
}

TEST(FailureContext, EachThreadCollectsItsOwnWork) {
  const auto here = FailureContext::InUnit("OnThisThread");
  auto other = std::async(std::launch::async, [] {
    try {
      const auto unit = FailureContext::InUnit("OnTheOther");
      Break();
    } catch (const std::exception& failure) {
      return lyra::diag::InternalFailure(failure).message;
    }
    return std::string{};
  });
  EXPECT_EQ(other.get(), "an invariant broke (in unit 'OnTheOther')");
}

}  // namespace

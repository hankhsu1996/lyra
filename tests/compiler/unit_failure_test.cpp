// The compiler failing through a fault of its own while it works on one unit
// is that unit's failure: it is reported with the unit it was working on, and
// the other units are still attempted, so one run accounts for every unit that
// breaks. The design root is worked on the same way. Nothing in a design can
// make the compiler break an invariant on request, so the break is made here,
// in what each unit is handed to.

#include <algorithm>
#include <cstddef>
#include <filesystem>
#include <fstream>
#include <gtest/gtest.h>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include <slang/diagnostics/Diagnostics.h>
#include <slang/diagnostics/TextDiagnosticClient.h>
#include <slang/driver/Driver.h>
#include <slang/text/SourceManager.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/compiler/compile.hpp"
#include "lyra/compiler/design_root.hpp"
#include "lyra/compiler/lower_design.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/frontend/slang_source_manager.hpp"
#include "lyra/hir/lowering.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/support/lowering_policy.hpp"

namespace {

using Entry = lyra::diag::DiagnosticSink::Entry;

constexpr std::string_view kTwoUnits = R"(
module Leaf(output int o);
  initial o = 1;
endmodule

module Top;
  int o;
  Leaf leaf (.o(o));
endmodule
)";

// Lowers `source` on `width` threads with every unit's own step handing its
// lowering to `breaks`, which breaks an invariant, and answers with what was
// reported.
template <typename Breaks>
auto ReportedWhen(std::string_view source, std::size_t width, Breaks breaks)
    -> std::vector<Entry> {
  const std::filesystem::path path =
      std::filesystem::temp_directory_path() /
      std::filesystem::path{
          ::testing::UnitTest::GetInstance()->current_test_info()->name()}
          .concat(".sv");
  {
    std::ofstream out(path);
    out << source;
  }

  slang::driver::Driver driver;
  driver.addStandardArgs();
  const std::string path_text = path.string();
  const std::vector<const char*> args{"lyra", path_text.c_str()};
  EXPECT_TRUE(
      driver.parseCommandLine(static_cast<int>(args.size()), args.data()));

  auto elaborated = lyra::compiler::RunFrontEnd(driver, slang::Diagnostics{});
  EXPECT_TRUE(elaborated.has_value()) << driver.textDiagClient->getString();
  if (!elaborated.has_value()) return {};

  lyra::diag::DiagnosticSink sink;
  auto design = lyra::compiler::DeclareUnits(
      std::move(elaborated->compilation), lyra::support::LoweringPolicy{}, sink,
      elaborated->sources);
  EXPECT_TRUE(design.has_value());
  if (!design.has_value()) return {};

  std::size_t consumed = 0;
  lyra::compiler::LowerToHir(
      *design, sink, width,
      [&](const lyra::hir::Lowering& lowered, const lyra::source::PresumedLocs&,
          lyra::diag::DiagnosticSink&) -> std::optional<int> {
        breaks(lowered);
        return std::nullopt;
      },
      [&consumed](int) { ++consumed; });
  EXPECT_EQ(consumed, 0U);
  EXPECT_TRUE(sink.HasErrors());
  return sink.Entries();
}

auto ReportedWhenEveryUnitBreaks(std::string_view source, std::size_t width)
    -> std::vector<Entry> {
  return ReportedWhen(source, width, [](const lyra::hir::Lowering&) {
    throw lyra::InternalError("an invariant broke");
  });
}

// The same, each unit breaking while it works on where its own scope is
// declared.
auto ReportedWhenEveryUnitBreaksAtItsScope(std::string_view source)
    -> std::vector<Entry> {
  return ReportedWhen(source, 1, [](const lyra::hir::Lowering& lowered) {
    const lyra::diag::FailureContext at(lowered.body.root_scope.span);
    throw lyra::InternalError("an invariant broke");
  });
}

auto NamesUnit(const Entry& report, std::string_view unit) -> bool {
  return report.diagnostic.message.contains(
      std::string("in unit '") + std::string(unit));
}

void ExpectEachUnitReported(const std::vector<Entry>& all) {
  // The design's two units and the unit `std`, which every design holds.
  ASSERT_EQ(all.size(), 3U);
  for (const Entry& report : all) {
    EXPECT_EQ(report.diagnostic.Kind(), lyra::diag::DiagKind::kInternalError);
    EXPECT_NE(
        report.diagnostic.message.find("an invariant broke"),
        std::string::npos);
  }
  for (const std::string_view unit : {"Leaf", "Top", "std"}) {
    EXPECT_TRUE(std::ranges::any_of(all, [&](const Entry& r) {
      return NamesUnit(r, unit);
    })) << unit;
  }
}

TEST(UnitFailure, EveryUnitThatBreaksIsReportedWithItsUnit) {
  ExpectEachUnitReported(ReportedWhenEveryUnitBreaks(kTwoUnits, 1));
}

TEST(UnitFailure, AUnitBreakingOnAnotherThreadIsReportedTheSame) {
  ExpectEachUnitReported(ReportedWhenEveryUnitBreaks(kTwoUnits, 2));
}

// A unit breaking while it works on a piece of its own source is reported
// there: the piece is one only the unit's own lowering can read, and the
// break does not take that away.
TEST(UnitFailure, AUnitBreakingAtAPieceOfItsSourceIsReportedThere) {
  const std::vector<Entry> all =
      ReportedWhenEveryUnitBreaksAtItsScope(kTwoUnits);
  ASSERT_EQ(all.size(), 3U);
  for (const Entry& report : all) {
    EXPECT_NE(
        report.diagnostic.message.find("an invariant broke"),
        std::string::npos);
  }
  // The design's two units are each declared at a piece of the text, which is
  // read after the units' lowerings are gone.
  for (const std::string_view unit : {"Leaf", "Top"}) {
    EXPECT_TRUE(std::ranges::any_of(all, [&](const Entry& r) {
      return NamesUnit(r, unit) &&
             r.SpanOf(r.diagnostic.span) != lyra::source::Span{};
    })) << unit;
  }
}

// The design root is worked on as a unit is: its break is reported, at the
// piece of its source it was working on, and what was reported before it is
// kept.
TEST(UnitFailure, TheDesignRootBreakingIsReportedAtItsPiece) {
  constexpr lyra::source::Span kTop{.start = 3, .end = 9};
  lyra::source::SpanTableBuilder numbering;
  const lyra::source::SpanId top = numbering.Enter(kTop).declared_at;
  const slang::SourceManager read;
  const lyra::frontend::SlangSourceManager manager(read);
  lyra::diag::DiagnosticSink sink;
  const std::optional<int> made = lyra::compiler::WorkOnDesignRoot(
      numbering.Table(), manager, sink,
      [&](const lyra::source::PresumedLocs&,
          lyra::diag::DiagnosticSink& refusals) -> std::optional<int> {
        refusals.Report(
            lyra::diag::Make(
                top, lyra::diag::DiagCode::kUnsupportedStatementForm,
                "this form is not yet supported"));
        const lyra::diag::FailureContext at(top);
        throw lyra::InternalError("an invariant broke");
      });
  EXPECT_FALSE(made.has_value());
  const std::vector<Entry>& all = sink.Entries();
  ASSERT_EQ(all.size(), 2U);
  for (const Entry& report : all) {
    EXPECT_EQ(report.SpanOf(report.diagnostic.span), kTop);
  }
  EXPECT_NE(
      all[1].diagnostic.message.find("an invariant broke"), std::string::npos)
      << all[1].diagnostic.message;
}

}  // namespace

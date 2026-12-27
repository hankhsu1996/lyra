// Whether a design written elsewhere is judged by everything it says of
// itself. Such a design is minutes and gigabytes and is run on a schedule, so
// what a run of one is held to is asked here of designs a few lines long: one
// that found itself wrong and ran to its end all the same must not pass.

#include "tests/framework/design_run.hpp"

#include <filesystem>
#include <gmock/gmock.h>
#include <gtest/gtest.h>
#include <optional>
#include <string>
#include <string_view>
#include <variant>

#include "conformance/framework/process.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/external_design.hpp"

namespace {

using conformance::framework::MakeScratchDir;
using lyra::test::Carry;
using lyra::test::CaseEnd;
using lyra::test::DesignCase;
using lyra::test::DesignStep;
using lyra::test::DesignStop;
using lyra::test::GotAllTheWay;
using testing::HasSubstr;
using testing::Not;

// Carries the design whose one source is `source`, which takes nothing and
// brings no check of its own.
auto CarrySource(std::string_view source) -> CaseEnd {
  const auto work = MakeScratchDir();
  if (!work) {
    ADD_FAILURE() << work.error();
    return GotAllTheWay{};
  }
  lyra::test::WriteFile(*work / "design.sv", source);
  const CaseEnd end = Carry(
      lyra::test::ResolveLyra(),
      DesignCase{
          .name = "small",
          .declaration = "[library]\nname = \"small\"\n"
                         "files = [\"design.sv\"]\n",
          .files = {},
          .arguments = {},
          .check = std::nullopt,
          .cycles = std::nullopt,
          .options = {},
          .build_options = {}},
      *work);
  std::filesystem::remove_all(*work);
  return end;
}

TEST(DesignRun, StopsWhereAnAssertionFailedThoughTheRunFinished) {
  const CaseEnd end = CarrySource(R"(module Top;
  bit clk, wrong;
  assert property (@(posedge clk) !wrong);
  initial begin
    wrong = 1;
    $warning("ahead of it");
    #1 clk = 1;
    #1 $display("finished");
    $finish;
  end
endmodule
)");
  const auto* stop = std::get_if<DesignStop>(&end);
  ASSERT_NE(stop, nullptr);
  EXPECT_EQ(stop->at, DesignStep::kCheck);
  EXPECT_THAT(stop->said, HasSubstr("design.sv:3:"));
  EXPECT_THAT(stop->said, HasSubstr("error: assertion failed"));
  // What is said opens with the error, however much the run reported first.
  EXPECT_THAT(stop->said, Not(HasSubstr("ahead of it")));
}

TEST(DesignRun, StopsWhereTheDesignReportedAnError) {
  const CaseEnd end = CarrySource(R"(module Top;
  initial begin
    $error("the scoreboard does not match");
    $finish;
  end
endmodule
)");
  const auto* stop = std::get_if<DesignStop>(&end);
  ASSERT_NE(stop, nullptr);
  EXPECT_EQ(stop->at, DesignStep::kCheck);
  EXPECT_THAT(stop->said, HasSubstr("the scoreboard does not match"));
}

// Neither what a design prints nor the text of a milder report is a report of
// an error, whatever words it holds.
TEST(DesignRun, GetsAllTheWayWhereNothingReportedIsAnError) {
  const CaseEnd end = CarrySource(R"(module Top;
  initial begin
    $display("design.sv:1:1: error: only printed");
    $warning("error: only a warning");
    $info("a.sv:1:1: error: only a remark");
    $finish;
  end
endmodule
)");
  const auto* stop = std::get_if<DesignStop>(&end);
  EXPECT_TRUE(std::holds_alternative<GotAllTheWay>(end))
      << (stop != nullptr ? stop->said : "a step ran out of time");
}

}  // namespace

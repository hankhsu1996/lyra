// What a built program holds for a process that is waiting: the place it
// resumes at, a record for each place it watches, and a few words of everything
// else a process has. What is held here is that a design of many waiting
// processes runs inside an address limit set by that, and so that nothing a
// process rarely uses is paid for by every one of them. And what it holds for
// one that has ended: nothing, once nothing can reach it any more; for the
// later times whose every event was taken back: an amount that does not grow
// with how many were; and for what a sampled variable held before a time slot
// passed over it: a copy of the variable, however many writes the pass made.
//
// How much a program asks for belongs to the build of the runtime, so this is a
// statement about the program as it is shipped.

#include <filesystem>
#include <fstream>
#include <gmock/gmock.h>
#include <gtest/gtest.h>
#include <string>
#include <string_view>
#include <vector>

#include "conformance/framework/process.hpp"
#include "conformance/framework/process_matchers.hpp"
#include "tests/framework/cli_fixture.hpp"

namespace {

using conformance::framework::ExitedWithCode;
using conformance::framework::MakeScratchDir;
using conformance::framework::RunChildProcess;
using conformance::framework::RunUnderAddressLimit;
using lyra::test::ResolveLyra;

// Eight thousand instances of a leaf that holds three procedures and is reached
// through three ports, every procedure waiting on one signal for the whole run.
constexpr std::string_view kDesign = R"(
module Leaf (
    input logic clk,
    input logic [7:0] d,
    output logic [7:0] q
);
  always @(posedge clk) q <= d;
  always @(d) if (d === 8'hff) $display("d is all ones");
  always @(q) if (q === 8'hff) $display("q is all ones");
endmodule

module Test;
  logic clk = 0;
  logic [7:0] d[8000];
  logic [7:0] q[8000];

  for (genvar i = 0; i < 8000; i++) begin : leaves
    Leaf u (
        .clk(clk),
        .d  (d[i]),
        .q  (q[i])
    );
  end

  initial begin
    #1 clk = 1;
    #1 $finish;
  end
endmodule
)";

// Twelve kibibytes an instance. The run asks for between sixty and seventy
// thousand, and one more kilobyte in each of its processes would take it past
// this.
constexpr int kAddressLimitKib = 96'000;

// Two hundred thousand steps, each starting a process that ends at once (LRM
// 9.3.2) and an update that waits for the next edge (LRM 9.4.5), so no more
// than one of either is alive at a time.
constexpr std::string_view kEndedExecutions = R"(
module Test;
  logic clk = 0;
  int spawned = 0;
  int landed = 0;
  initial begin
    repeat (200000) begin
      fork
        spawned++;
      join_none
      landed <= @(posedge clk) landed + 1;
      #1 clk = 1;
      #1 clk = 0;
    end
    #1;
    if (spawned != 200000 || landed != 200000)
      $fatal(1, "spawned %0d and landed %0d", spawned, landed);
  end
endmodule
)";

// The run needs about twenty-four thousand kibibytes with nothing left over
// from the executions it ended, and would ask for nearly two hundred thousand
// more were each of them kept.
constexpr int kEndedAddressLimitKib = 48'000;

// Two hundred thousand transactions, each racing a timeout far ahead against
// the work it guards and taking the timeout back once the work is done (LRM
// 9.6.3), so every one of them names a later time that never holds anything
// once it is reached for.
constexpr std::string_view kTakenBackTimeouts = R"(
module Test;
  int done = 0;
  initial begin
    repeat (200000) begin
      fork
        #1000000;
        #10 done++;
      join_any
      disable fork;
    end
    if (done != 200000 || $time != 2000000)
      $fatal(1, "%0d done at %0t", done, $time);
  end
endmodule
)";

// What the run holds of the timeouts it took back stays bounded, and would
// grow by about two hundred thousand kibibytes were every one kept.
constexpr int kTakenBackAddressLimitKib = 48'000;

// A million elements of four bytes, each written in one time slot, one after
// another, of an array something samples (LRM 16.5.1).
constexpr std::string_view kSampledArrayPass = R"(
module Test;
  int mem[1048576];
  int at = 1048575;
  initial begin
    #1 mem[0] = 5;
    #1;
    for (int i = 0; i < 1048576; i++) mem[i] = i + 1;
    if ($sampled(mem[at]) != 0 || mem[at] != 1048576)
      $fatal(1, "%0d was %0d", mem[at], $sampled(mem[at]));
    #1;
    if ($sampled(mem[at]) != 1048576) $fatal(1, "now %0d", $sampled(mem[at]));
  end
endmodule
)";

// The array and the copy its sampled value is read from, and nothing that
// follows how many elements the slot wrote: a record of each would ask
// for more than fifty thousand kibibytes besides.
constexpr int kSampledArrayAddressLimitKib = 48'000;

// Builds `design` on the execution backend and runs it under `limit_kib`.
void RunsInside(std::string_view design, int limit_kib) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << design;
  const auto program = *tmp_or / "sim";

  const std::vector<std::string> build = {
      "build",
      "--backend",
      "llvm",
      "--top",
      "Test",
      "--cache-dir",
      (*tmp_or / "cache").string(),
      "-o",
      program.string(),
      src.string()};
  const auto built = RunChildProcess(lyra, build);
  ASSERT_THAT(built, ExitedWithCode(0))
      << built.stdout_text << built.stderr_text;

  const auto ran = RunUnderAddressLimit(program, {}, limit_kib);
  EXPECT_THAT(ran, ExitedWithCode(0))
      << "under " << limit_kib << " KiB the program said:\n"
      << ran.stderr_text;
}

TEST(RunMemory, AWaitingProcessHoldsWhatItHas) {
  RunsInside(kDesign, kAddressLimitKib);
}

TEST(RunMemory, AnEndedExecutionIsLetGo) {
  RunsInside(kEndedExecutions, kEndedAddressLimitKib);
}

TEST(RunMemory, ATimeoutTakenBackIsLetGo) {
  RunsInside(kTakenBackTimeouts, kTakenBackAddressLimitKib);
}

TEST(RunMemory, APassOverASampledArrayIsOneRun) {
  RunsInside(kSampledArrayPass, kSampledArrayAddressLimitKib);
}

}  // namespace

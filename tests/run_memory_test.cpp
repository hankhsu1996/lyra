// What a built program holds for a process that is waiting: the place it
// resumes at, a record for each place it watches, and a few words of everything
// else a process has. What is held here is that a design of many waiting
// processes runs inside an address limit set by that, and so that nothing a
// process rarely uses is paid for by every one of them. And what it holds for
// one that has ended: nothing, once no handle names it; for each block a thread
// was started in: one record, however often it was started in it; for the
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

// A task that starts itself again in a thread, two hundred thousand times over,
// so each thread is started within every one before it, all ended but the last,
// which a disable of the task still ends (LRM 9.6.2).
constexpr std::string_view kRestartingTask = R"(
module Test;
  int restarts = 0;
  int at_disable;
  task automatic restart();
    fork
      begin
        #1 restarts++;
        restart();
      end
    join_none
  endtask
  initial begin
    restart();
    #200000 disable restart;
    at_disable = restarts;
    #5;
    if (at_disable < 199999 || restarts != at_disable)
      $fatal(1, "%0d restarts, then %0d", at_disable, restarts);
  end
endmodule
)";

// The one thread alive at a time, and nothing of those before it: a few words
// kept of each would ask for tens of thousands of kibibytes besides.
constexpr int kRestartingTaskAddressLimitKib = 32'000;

// Four thousand enables of one task inside each other, each starting a thread,
// so the last thread is started within the task four thousand times over.
constexpr std::string_view kThreadPerEnable = R"(
module Test;
  int ended = 0;
  task automatic down(int levels);
    fork
      #100 ended++;
    join_none
    if (levels > 1) down(levels - 1);
  endtask
  initial begin
    down(4000);
    #1 disable down;
    #200;
    if (ended != 0) $fatal(1, "%0d threads ran on", ended);
    down(4000);
    #200;
    if (ended != 4000) $fatal(1, "%0d threads ended", ended);
  end
endmodule
)";

// A record for each thread, where one for each enable around each thread would
// ask for more than seven hundred thousand kibibytes.
constexpr int kThreadPerEnableAddressLimitKib = 64'000;

// A hundred thousand threads, each started by the one before it and all alive,
// ended by each thing that ends a thread with its descendants (LRM 9.6.3, 9.7)
// and by the end of the run.
constexpr std::string_view kDeepLineage = R"(
module Test;
  int started = 0;
  int ran_on = 0;
  process top;
  function automatic void nest(int levels);
    fork
      if (levels > 0) begin
        started++;
        nest(levels - 1);
        #1000 ran_on++;
      end
    join_none
  endfunction
  initial begin
    nest(100000);
    #1 disable fork;
    fork
      begin
        top = process::self();
        nest(100000);
      end
    join_none
    #1 top.kill();
    #2000;
    if (started != 200000 || ran_on != 0)
      $fatal(1, "%0d started and %0d ran on", started, ran_on);
    nest(100000);
    #1 $finish;
  end
endmodule
)";

// What the threads alive at once hold, about a kibibyte each. Ending them
// asks for no stack that grows with how deep they lie.
constexpr int kDeepLineageAddressLimitKib = 256'000;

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

TEST(RunMemory, ATaskRestartingItselfHoldsItsLastThread) {
  RunsInside(kRestartingTask, kRestartingTaskAddressLimitKib);
}

TEST(RunMemory, AThreadHoldsEachTaskItWasStartedInOnce) {
  RunsInside(kThreadPerEnable, kThreadPerEnableAddressLimitKib);
}

TEST(RunMemory, ThreadsEndHoweverDeepTheyLie) {
  RunsInside(kDeepLineage, kDeepLineageAddressLimitKib);
}

}  // namespace

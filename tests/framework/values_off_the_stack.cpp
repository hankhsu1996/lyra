#include "tests/framework/values_off_the_stack.hpp"

#include <filesystem>
#include <format>
#include <fstream>
#include <gmock/gmock.h>
#include <gtest/gtest.h>
#include <iterator>
#include <span>
#include <string>
#include <string_view>
#include <vector>

#include "conformance/framework/process.hpp"
#include "conformance/framework/process_matchers.hpp"
#include "lyra/driver/subprocess.hpp"
#include "tests/framework/cli_fixture.hpp"

namespace lyra::test {

namespace {

using conformance::framework::ExitedWithCode;
using conformance::framework::MakeScratchDir;
using conformance::framework::RunChildProcess;

// A design whose every value is twice the stack it is run on: one of each kind
// a frame would otherwise keep or an operation make whole -- a sum, a shift, a
// concatenation, a concatenation's cut of a variable, of an argument, of a
// local, of a member of one and of what a fork captures, a part, an element
// popped from each end of a queue, an answer and a member of one, a sort, a
// stream and its inverse, a structure's copy, comparison and stream, a union's
// copy and comparison, a net of each kind resolving two drivers, a write into a
// member of an element, a merge under an unknown condition, a task's variable
// and what it completes with, a variable kept across a wait and captured by
// what it forks, an update deferred with and without a delay, one whose
// captures are each small and together large, a parameter left to its default,
// overridden, and of a structure type, a value named on the command line, a
// memory loaded from a file as text and as bytes, a change waited on, a value
// forced and released, its sampled value, an element of a net of an array
// forced and released, a net no net type resolves forced whole and released,
// one a loop's step discards, one a dump reads, and an array handed to C by
// reference in each direction -- each checked against what it must hold. A list
// of arguments longer than a frame keeps is checked beside them, and so are
// locals each as large as a frame keeps one and together many times the stack:
// in a function, which hands one by reference and a value made of them by
// value, in a method, in a process that is done with them before it first
// waits, in a branch it forks, and in a process that waits on one and forks a
// branch reading them; beside a function declaring as many as a frame keeps
// together and one discarding as many values of that size.
constexpr int kManyArguments = 200;
constexpr int kManyLocals = 600;
constexpr int kLocalsAFrameKeeps = 16;

constexpr std::string_view kValuesPastTheStack = R"(
typedef struct packed { logic [4194303:0] w; } packed_wide_t;

module Holder #(
    parameter logic [4194303:0] P = {4194304{1'b1}},
    parameter logic [4194303:0] Q = '0,
    parameter packed_wide_t S = '{w: '1}
) (output logic p, q, s);
  assign p = P[4194303];
  assign q = Q[100];
  assign s = S.w[7];
endmodule

typedef struct {
  real level;
  logic [7:0] data [524288];
} loose_t;

module Loose (input loose_t port);
endmodule

module Test;
  typedef logic [4194303:0] wide_t;
  typedef int arr_t [262144];
  typedef struct { int head; arr_t body; } rec_t;

  import "DPI-C" function void fill_many(output arr_t d);
  import "DPI-C" function void double_many(inout arr_t d);

  function automatic wide_t twice(wide_t w);
    return w + w;
  endfunction

  function automatic rec_t headed(int h);
    rec_t q;
    q.head = h;
    return q;
  endfunction

  task automatic later_ones(output wide_t o);
    #1;
    o = '1;
  endtask

  task automatic kept_across(output bit kept);
    wide_t v;
    v = '1;
    #1;
    fork
      begin
        #1;
        kept = v === '1;
      end
    join
  endtask

  // A value past the stack cut into a head past the stack and two narrow parts
  // a frame holds, which take their bits from one read of the value.
  typedef logic [8388607:0] joined_t;
  typedef logic [8388591:0] head_t;
  typedef struct { joined_t whole; int tag; } holding_t;

  function automatic bit cut_of(joined_t whole);
    head_t h;
    logic [7:0] m, t;
    {h, m, t} = whole;
    return h === whole[8388607:16] && m === whole[15:8] && t === whole[7:0];
  endfunction

  function automatic bit cut_of_local(head_t head);
    joined_t whole = {head, 8'h3C, 8'h5A};
    head_t h;
    logic [7:0] m, t;
    {h, m, t} = whole;
    return h === head && m === 8'h3C && t === 8'h5A;
  endfunction

  function automatic bit cut_of_member(head_t head);
    holding_t holding;
    head_t h;
    logic [7:0] m, t;
    holding.whole = {head, 8'h3C, 8'h5A};
    holding.tag = 1;
    {h, m, t} = holding.whole;
    return h === head && m === 8'h3C && t === 8'h5A;
  endfunction

  task automatic cut_captured(output bit cut);
    joined_t whole;
    whole = {{8388592{1'b1}}, 8'h3C, 8'h5A};
    fork
      begin
        head_t h;
        logic [7:0] m, t;
        #1;
        {h, m, t} = whole;
        cut = h === '1 && m === 8'h3C && t === 8'h5A;
      end
    join
  endtask

  function automatic bit by_ref(ref logic [4095:0] v);
    return v === '1;
  endfunction

  function automatic bit by_value(logic [4095:0] v);
    return v === '1;
  endfunction

  function automatic logic [4095:0] ones();
    return '1;
  endfunction

  function automatic bit many_locals();
    logic [4095:0] MANY_LOCALS;
    return (MANY_ENDS) === '1 && by_ref(MANY_LAST) && by_value(MANY_ENDS);
  endfunction

  function automatic bit locals_a_frame_keeps();
    logic [4095:0] FEW_LOCALS;
    return (FEW_ENDS) === '1;
  endfunction

  function automatic bit many_discarded();
    MANY_DISCARDS
    return 1;
  endfunction

  class ManyLocals;
    function bit check();
      logic [4095:0] MANY_LOCALS;
      return (MANY_ENDS) === '1;
    endfunction
  endclass

  wide_t dumped = {1'b1, {4194302{1'b0}}, 1'b1};
  initial begin
    $dumpfile("DUMPFILE");
    $dumpvars(0, dumped);
  end

  bit locals_before_wait, locals_in_fork, captured, waited;
  initial begin
    automatic logic [4095:0] MANY_LOCALS;
    locals_before_wait = (MANY_ENDS) === '1;
    #1;
  end
  initial fork
    begin
      automatic logic [4095:0] MANY_LOCALS;
      #1;
      locals_in_fork = (MANY_ENDS) === '1;
    end
  join
  initial begin
    automatic logic [4095:0] MANY_LOCALS;
    fork
      #1 MANY_LAST = '0;
    join_none
    @(MANY_LAST);
    waited = MANY_LAST === '0;
    fork
      begin
        #1;
        captured = p0 === '1 && MANY_LAST === '0;
      end
    join
  end
  initial begin
    automatic ManyLocals held = new;
    #4;
    if (!many_locals()) $fatal(1, "the function's many locals");
    if (!locals_a_frame_keeps()) $fatal(1, "the locals a frame keeps");
    if (!many_discarded()) $fatal(1, "the values discarded");
    if (!held.check()) $fatal(1, "the method's many locals");
    if (!locals_before_wait) $fatal(1, "the locals done with before a wait");
    if (!locals_in_fork) $fatal(1, "the forked branch's many locals");
    if (!waited) $fatal(1, "the local past the budget waited on");
    if (!captured) $fatal(1, "the locals a forked branch captures");
  end

  typedef logic [7:0] mem_t [524288];
  typedef union { wide_t w; mem_t x; } u_t;

  wide_t a, b, nb, late, later;
  head_t cut_head;
  logic [7:0] cut_mid, cut_tail;
  logic [4095:0] mid, mid_later;
  logic hp, hq, hs;
  Holder #(.Q({4194304{1'b1}})) h(.p(hp), .q(hq), .s(hs));
  mem_t ma;
  u_t u, v;
  wire wide_t wn;
  wire mem_t mn;
  wire u_t un;
  loose_t loose_source, loose_forced;
  Loose loose (.port(loose_source));
  assign wn = nb;
  assign wn = nb;
  assign mn = ma;
  assign mn = ma;
  assign un = u;
  assign un = u;
  logic [8388607:0] cat;
  logic [8388639:0] rbits;
  arr_t x, y, crossed;
  rec_t r, s;
  rec_t rs [2];
  wide_t m [2];
  wide_t queued [$];
  logic c;
  int fd;
  int changes;
  bit kept, cut_kept;
  string text;

  always @(a) changes++;

  initial begin
    nb = 5;
    ma[3] = 8'h7;
    u.w = 5;
    #1;
    if (wn !== 5) $fatal(1, "the wide net");
    if (mn[3] !== 8'h7) $fatal(1, "the array net");
    if (un.w !== 5) $fatal(1, "the union net");
    force mn[3] = 8'h9;
    #1;
    if (mn[3] !== 8'h9) $fatal(1, "the forced element of the array net");
    release mn[3];
    #1;
    if (mn[3] !== 8'h7) $fatal(1, "the released element of the array net");
    loose_source.data[2] = 8'h1;
    loose_forced.data[2] = 8'h2;
    loose_forced.level = 2.5;
    force loose.port = loose_forced;
    #1;
    if (loose.port.data[2] !== 8'h2 || loose.port.level != 2.5)
      $fatal(1, "the forced net no net type resolves");
    release loose.port;
    #1;
    if (loose.port.data[2] !== 8'h1)
      $fatal(1, "the released net no net type resolves");
    v = u;
    if (v != u || v.w !== 5) $fatal(1, "the union's copy and comparison");
    if (hp !== 1'b1 || hq !== 1'b1 || hs !== 1'b1) $fatal(1, "the parameters");
    late <= wn;
    later <= #1 wn;
    mid = '1;
    mid_later <= #1 mid;
    #2;
    if (late !== 5 || later !== 5) $fatal(1, "the deferred updates");
    if (mid_later !== '1) $fatal(1, "the update whose captures together are large");
  end

  initial begin
    a = '1;
    b = 1;
    a = a + b;
    if (a !== '0) $fatal(1, "the sum wrapped to %h", a[7:0]);
    b = twice(b << 100);
    if (b[101] !== 1'b1 || b[100] !== 1'b0) $fatal(1, "the doubled shift");
    cat = {b, a};
    if (cat[4194304 + 101] !== 1'b1) $fatal(1, "the concatenation");
    cat[15:0] = 16'h3C5A;
    {cut_head, cut_mid, cut_tail} = cat;
    if (cut_head !== cat[8388607:16] || cut_mid !== 8'h3C || cut_tail !== 8'h5A)
      $fatal(1, "the cut");
    if (!cut_of(cat)) $fatal(1, "the cut of an argument");
    if (!cut_of_local(cat[8388607:16])) $fatal(1, "the cut of a local");
    if (!cut_of_member(cat[8388607:16])) $fatal(1, "the cut of a member");
    a = cat[8388607:4194304];
    if (a !== b) $fatal(1, "the part");
    queued.push_back('1);
    queued.push_back(b);
    a = queued.pop_back();
    if (a !== b) $fatal(1, "the element popped from the back");
    a = queued.pop_front();
    if (a !== '1 || queued.size() != 0)
      $fatal(1, "the element popped from the front");

    foreach (x[i]) x[i] = 262143 - i;
    x.sort();
    if (x[0] != 0 || x[262143] != 262143) $fatal(1, "the sort");
    x.reverse();
    if (x[0] != 262143) $fatal(1, "the reverse");
    cat = {>>{x}};
    y = {>>{cat}};
    if (y != x) $fatal(1, "the stream");
    fill_many(crossed);
    double_many(crossed);
    if (crossed[1] != 2 || crossed[262143] != 524286)
      $fatal(1, "the array handed to C by reference");

    r.head = 7;
    r.body = x;
    s = r;
    if (s != r) $fatal(1, "the structure's copy");
    rbits = {>>{r}};
    s.head = 0;
    s = {>>{rbits}};
    if (s != r) $fatal(1, "the structure's stream");
    s = headed(5);
    if (s.head != 5 || headed(9).head != 9) $fatal(1, "the answered structure");
    rs[1].head = 3;
    if (rs[1].head != 3 || rs[0].head != 0) $fatal(1, "the element's member");

    c = 1'bx;
    y = c ? x : x;
    if (y != x) $fatal(1, "the merge");

    later_ones(b);
    if (b !== '1) $fatal(1, "the task's output");
    for (int i = 0; i < 2; twice(b)) i++;
    kept_across(kept);
    if (!kept) $fatal(1, "the variable kept across a wait and captured");
    cut_captured(cut_kept);
    if (!cut_kept) $fatal(1, "the cut of what a fork captures");
    text = $sformatf("MANY_FORMATS", MANY_ARGUMENTS);
    if (text.len() != MANY_LENGTH) $fatal(1, "the list of many arguments");
    if (!$value$plusargs("wide=%h", a) || a !== 'hf)
      $fatal(1, "the value named on the command line");

    $readmemh("MEMORY", m);
    if (m[0][3:0] !== 4'ha || m[1][7:4] !== 4'h5) $fatal(1, "the memory");
    fd = $fopen("MEMORY", "rb");
    if ($fread(m, fd) == 0) $fatal(1, "the memory read as bytes");
    $fclose(fd);

    changes = 0;
    force a = '0;
    #1;
    if (a !== '0 || changes == 0) $fatal(1, "the forced value");
    release a;
    a = 1;
    if (a !== 1) $fatal(1, "the released value");
    #1;
    if ($sampled(a) !== 1) $fatal(1, "the sampled value");
  end
endmodule
)";

// The C side of the array handed by reference, which fills it with each
// element's index and doubles what it is handed.
constexpr std::string_view kForeignArrays = R"(
void fill_many(int* d) {
  for (int i = 0; i < 262144; ++i) d[i] = i;
}
void double_many(int* d) {
  for (int i = 0; i < 262144; ++i) d[i] *= 2;
}
)";

}  // namespace

auto ExpectValuesKeptOffTheStack(std::span<const std::string> build_options)
    -> void {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto memory = *tmp_or / "memory.hex";
  std::ofstream(memory) << "a\n5a\n";
  // A list of arguments longer than a frame keeps, each its own number.
  std::string formats;
  std::string arguments;
  std::string printed;
  for (int i = 0; i < kManyArguments; ++i) {
    formats += "%0d";
    arguments += std::format("{}{}", i == 0 ? "" : ", ", i);
    printed += std::to_string(i);
  }
  // Locals all ones, each named once, and the first and the last of them.
  const auto locals = [](int count) {
    std::string declared;
    for (int i = 0; i < count; ++i) {
      declared += std::format("{}p{} = '1", i == 0 ? "" : ", ", i);
    }
    return std::pair{declared, std::format("p0 & p{}", count - 1)};
  };
  const auto [many_locals, many_ends] = locals(kManyLocals);
  const auto [few_locals, few_ends] = locals(kLocalsAFrameKeeps);
  std::string discards;
  for (int i = 0; i < kManyLocals; ++i) {
    discards += "void'(ones());\n";
  }
  std::string design(kValuesPastTheStack);
  const auto replace = [&](std::string_view name, const std::string& with) {
    for (std::size_t at = design.find(name); at != std::string::npos;
         at = design.find(name, at + with.size())) {
      design.replace(at, name.size(), with);
    }
  };
  const auto dump = *tmp_or / "dumped.vcd";
  replace("DUMPFILE", dump.string());
  replace("MEMORY", memory.string());
  replace("MANY_FORMATS", formats);
  replace("MANY_ARGUMENTS", arguments);
  replace("MANY_LENGTH", std::to_string(printed.size()));
  replace("MANY_LOCALS", many_locals);
  replace("MANY_ENDS", many_ends);
  replace("MANY_LAST", std::format("p{}", kManyLocals - 1));
  replace("MANY_DISCARDS", discards);
  replace("FEW_LOCALS", few_locals);
  replace("FEW_ENDS", few_ends);
  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << design;
  const auto foreign = *tmp_or / "foreign.c";
  std::ofstream(foreign) << kForeignArrays;
  auto sh_or = lyra::driver::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value());

  const auto program = *tmp_or / "program";
  std::vector<std::string> build = {
      "build",
      "--top",
      "Test",
      "--cache-dir",
      (*tmp_or / "cache").string(),
      "-o",
      program.string(),
      "--dpi-link",
      foreign.string()};
  build.insert(build.end(), build_options.begin(), build_options.end());
  build.push_back(src.string());
  const auto built = RunChildProcess(lyra, build);
  ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;

  const std::vector<std::string> run = {
      "-c",
      std::format("ulimit -s 512 && exec '{}' +wide=f", program.string())};
  const auto ran = RunChildProcess(*sh_or, run);
  EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;

  // The dump read every bit of the variable where the design holds it.
  std::ifstream dumped_file(dump);
  const std::string dumped_text(
      (std::istreambuf_iterator<char>(dumped_file)),
      std::istreambuf_iterator<char>());
  EXPECT_NE(
      dumped_text.find(std::format("b1{}1 ", std::string(4194302, '0'))),
      std::string::npos)
      << "the dumped variable's value";
}

}  // namespace lyra::test

#include "tests/framework/values_off_the_stack.hpp"

#include <array>
#include <cstddef>
#include <filesystem>
#include <format>
#include <fstream>
#include <gmock/gmock.h>
#include <gtest/gtest.h>
#include <iterator>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "conformance/framework/process.hpp"
#include "conformance/framework/process_matchers.hpp"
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
// reference in each direction -- each checked against what it must hold. Lists
// of parts are checked beside them, each part made for the list -- the strings
// a concatenation joins, the unit an array repeats, what a print prints, the
// branches a fork starts, the events a process waits on -- both longer than a
// frame keeps one and short but in a frame that keeps no more; and so are
// locals each as large as a frame keeps one and together many times the stack:
// in a function, which hands one by reference and a value made of them by
// value, in a method, in a process that is done with them before it first
// waits, in a branch it forks, and in a process that waits on one and forks a
// branch reading them; beside a function declaring as many as a frame keeps
// together and one discarding as many values of that size. So is a value built
// from parts: a structure, an array of each length and of many small elements,
// a tagged union, each held by a variable, a property, a parameter, a
// container, an answer, a deferred update of the whole and of each part, and a
// deferred assertion. And so is a tagged union whose tag alone is read, by a
// pattern or by a constraint.
constexpr int kManyParts = 200;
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

// Each value here is built from parts, at least one of them past the stack or
// all of them past it together.
typedef int part_t [262144];
typedef struct { int head; part_t body; } pair_t;

function automatic part_t part(int v);
  foreach (part[i]) part[i] = v;
endfunction

function automatic bit is_part(part_t p, int v);
  return p[0] == v && p[262143] == v;
endfunction

module BuiltParameter #(parameter part_t P = '{default: 7}) ();
  initial if (!is_part(P, 7) && !is_part(P, 8)) $fatal(1, "the array parameter");
endmodule

module Built;
  typedef struct { part_t only; } one_t;
  typedef struct { string name; part_t body; } owning_t;
  typedef struct { pair_t inner; string name; } nested_t;
  typedef pair_t pairs_t [2];
  typedef pair_t single_t [1];
  typedef union tagged { void None; int Few; part_t Many; owning_t Owned; } sum_t;
  typedef union tagged { part_t Many; int Few; } plain_sum_t;
  typedef logic [4095:0] small_t;
  typedef small_t smalls_t [ELEMENT_COUNT];

  class Holding;
    pair_t held = '{1, part(2)};
    static pair_t shared;
    function new(pair_t other);
      if (!is_part(held.body, 2)) $fatal(1, "the property's initial value");
      held = other;
    endfunction
  endclass

  BuiltParameter given ();
  BuiltParameter #(.P('{default: 8})) overridden ();

  function automatic bit structures();
    pair_t pair = '{1, part(2)};
    one_t one = '{part(3)};
    owning_t owning = '{"a name longer than a string keeps in place", part(4)};
    owning_t copied = owning;
    nested_t nested = '{'{5, part(6)}, "a name"};
    return pair.head == 1 && is_part(pair.body, 2) && is_part(one.only, 3) &&
           copied.name == owning.name && is_part(copied.body, 4) &&
           nested.inner.head == 5 && is_part(nested.inner.body, 6);
  endfunction

  function automatic bit arrays();
    pairs_t pairs = '{'{1, part(2)}, '{3, part(4)}};
    single_t single = '{'{5, part(6)}};
    pair_t repeated = '{7, part(8)};
    pairs_t filled = '{default: repeated};
    return pairs[0].head == 1 && is_part(pairs[0].body, 2) &&
           pairs[1].head == 3 && is_part(pairs[1].body, 4) &&
           single[0].head == 5 && is_part(single[0].body, 6) &&
           filled[1].head == 7 && is_part(filled[1].body, 8);
  endfunction

  function automatic bit many_elements(small_t one);
    smalls_t smalls = '{ELEMENT_LIST};
    return smalls[0] === one &&
           smalls[ELEMENT_COUNT - 1] === (one << (ELEMENT_COUNT - 1));
  endfunction

  function automatic bit unions();
    plain_sum_t plain;
    sum_t sum = tagged Owned ('{"a name longer than a string keeps in place",
                                part(2)});
    sum_t copied = sum;
    if (!is_part(plain.Many, 0)) return 0;
    plain = tagged Many (part(1));
    if (!is_part(plain.Many, 1)) return 0;
    if (copied.Owned.name != sum.Owned.name || !is_part(copied.Owned.body, 2))
      return 0;
    sum = tagged Many (part(3));
    if (!is_part(sum.Many, 3)) return 0;
    sum = tagged Few (4);
    if (sum.Few != 4) return 0;
    return 1;
  endfunction

  // Which member a union holds, asked by patterns and by a constraint.
  class Drawn;
    rand int drawn;
    plain_sum_t sum = tagged Few (3);
    constraint c { drawn == sum.Few; }
  endclass

  function automatic bit tags();
    typedef struct { int head; sum_t sum; } outer_t;
    Drawn drawing = new;
    outer_t outer;
    sum_t sum = tagged None;
    int few = 0;
    outer.sum = tagged Few (4);
    if (sum matches tagged None &&& outer matches '{head: 0, sum: tagged Few .n})
      few = n;
    if (few != 4) return 0;
    case (outer.sum) matches
      tagged Many .many: return 0;
      tagged Few 4: ;
      default: return 0;
    endcase
    return drawing.randomize() && drawing.drawn == 3;
  endfunction

  function automatic bit containers();
    pair_t queued [$], dynamic [], keyed [int], found [$];
    pair_t pair = '{1, part(2)};
    Holding holding = new('{3, part(4)});
    Holding::shared = holding.held;
    queued.push_back('{5, part(6)});
    queued = {queued, pair};
    dynamic = new[2]('{pair, '{7, part(8)}});
    keyed[4] = '{9, part(10)};
    found = queued.find(x) with (x.head == 5);
    pair = dynamic[1].head > 3 ? dynamic[1] : '{0, part(0)};
    return queued.size() == 2 && is_part(queued[1].body, 2) &&
           is_part(keyed[4].body, 10) && is_part(Holding::shared.body, 4) &&
           is_part(found[0].body, 6) && is_part(pair.body, 8);
  endfunction

  task automatic give(output pair_t pair, output int count);
    pair = '{1, part(2)};
    count = 3;
  endtask

  pair_t given_back, now, later, reported, in_parts;
  int count, reports;
  function automatic void report(pair_t pair);
    if (pair.head == 4 && is_part(pair.body, 5)) reports++;
  endfunction

  initial begin
    if (!structures()) $fatal(1, "the structures built from parts");
    if (!arrays()) $fatal(1, "the arrays built from parts");
    if (!many_elements(1)) $fatal(1, "the array of many elements");
    if (!unions()) $fatal(1, "the tagged unions built from parts");
    if (!tags()) $fatal(1, "the tags read");
    if (!containers()) $fatal(1, "the containers' elements built from parts");
    give(given_back, count);
    if (count != 3 || !is_part(given_back.body, 2))
      $fatal(1, "the task's two outputs");
    now <= '{1, part(2)};
    later <= #1 '{3, part(4)};
    reported = '{4, part(5)};
    assert final (0) else report(reported);
    in_parts.head <= reported.head;
    in_parts.body <= reported.body;
    #2;
    if (!is_part(now.body, 2) || !is_part(later.body, 4))
      $fatal(1, "the deferred updates built from parts");
    if (in_parts.head != 4 || !is_part(in_parts.body, 5))
      $fatal(1, "the deferred updates of each part");
    if (reports != 1) $fatal(1, "the deferred assertion's captures");
  end
endmodule

module Test;
  Built built ();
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

  // Texts no string holds within itself, so each is storage of its own.
  function automatic string text_of(int n);
    return $sformatf("a text whose last characters are %0d", n);
  endfunction

  function automatic string texts_up_to(int count);
    string joined = "";
    for (int i = 0; i < count; i++) joined = {joined, text_of(i)};
    return joined;
  endfunction

  typedef string texts_t [2 * MANY_PARTS];
  typedef string few_texts_t [4];
  typedef wide_t wides_t [4];

  function automatic bit repeats_many_texts();
    texts_t texts = '{2{MANY_TEXTS}};
    foreach (texts[i]) if (texts[i] != text_of(i % MANY_PARTS)) return 0;
    return 1;
  endfunction

  function automatic bit repeats_wide_values(wide_t w);
    wides_t wides = '{2{twice(w), w}};
    return wides[0] === w + w && wides[1] === w && wides[2] === w + w &&
           wides[3] === w;
  endfunction

  function automatic bit lists_in_a_full_frame();
    logic [4095:0] FEW_LOCALS;
    string joined = {text_of(0), text_of(1), text_of(2)};
    few_texts_t texts = '{2{text_of(3), text_of(4)}};
    string printed = $sformatf("%s%s%s", text_of(0), text_of(1), text_of(2));
    return (FEW_ENDS) === '1 && joined == texts_up_to(3) &&
           printed == joined && texts[2] == text_of(3) &&
           texts[3] == text_of(4);
  endfunction

  bit many_ticks [MANY_PARTS];
  bit many_branched [MANY_PARTS];
  bit few_branched [2];
  bit many_ticked, few_ticked;

  task automatic branches_in_a_full_frame(output bit kept);
    logic [4095:0] FEW_LOCALS;
    fork
      #1 few_branched[0] = 1;
      #2 few_branched[1] = 1;
    join
    kept = (FEW_ENDS) === '1 && few_branched[0] && few_branched[1];
  endtask

  task automatic events_in_a_full_frame(output bit ticked);
    logic [4095:0] FEW_LOCALS;
    @(posedge many_ticks[0] or posedge many_ticks[MANY_PARTS - 1]);
    ticked = (FEW_ENDS) === '1;
  endtask

  initial begin
    @(MANY_EVENTS);
    many_ticked = 1;
  end
  initial events_in_a_full_frame(few_ticked);
  initial begin
    automatic string format = "MANY_TEXT_FORMATS";
    automatic bit branches_kept;
    if ({MANY_TEXTS} != texts_up_to(MANY_PARTS))
      $fatal(1, "the concatenation of many strings");
    if (!repeats_many_texts()) $fatal(1, "the repeated list of many strings");
    if (!repeats_wide_values(5)) $fatal(1, "the repeated list of wide values");
    if (!lists_in_a_full_frame()) $fatal(1, "the lists in a full frame");
    if ($sformatf("MANY_TEXT_FORMATS", MANY_TEXTS) != texts_up_to(MANY_PARTS))
      $fatal(1, "the print of many strings");
    if ($sformatf(format, MANY_TEXTS) != texts_up_to(MANY_PARTS))
      $fatal(1, "the print of many strings by a computed format");
    fork
      MANY_BRANCHES
    join
    foreach (many_branched[i])
      if (!many_branched[i]) $fatal(1, "the branch %0d of many", i);
    branches_in_a_full_frame(branches_kept);
    if (!branches_kept) $fatal(1, "the branches in a full frame");
    many_ticks[MANY_PARTS - 1] = 1;
    #1;
    if (!many_ticked) $fatal(1, "the last of many events");
    if (!few_ticked) $fatal(1, "the events in a full frame");
  end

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

// A design for a build told to coalesce what an always_comb writes, which keeps
// the value a write replaces and exchanges it with the variable's. Two waits
// name one structure, one of them a member alone, so the member's own value is
// kept first and the structure's after it.
constexpr std::string_view kExchangedValuesPastTheStack = R"(
module Test;
  typedef int part_t [262144];
  typedef struct { int head; part_t body; } pair_t;
  pair_t source, combined;
  int member_seen, whole_seen;
  function automatic int first_of(part_t p);
    return p[0];
  endfunction
  function automatic int sum_of(pair_t pair);
    return pair.head + pair.body[1];
  endfunction
  always_comb member_seen = first_of(combined.body);
  always_comb whole_seen = sum_of(combined);
  always_comb begin
    combined.body = source.body;
    combined = source;
  end
  initial begin
    #1;
    source.head = 4;
    source.body[0] = 5;
    source.body[1] = 6;
    #1;
    if (member_seen != 5 || whole_seen != 10)
      $fatal(1, "the structure and its member waited on together");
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

// Builds the design of the file `source` in `dir` with `options`, and expects
// it to run to its end on a stack of half a megabyte.
void ExpectRunsOnASmallStack(
    const std::filesystem::path& dir, const std::filesystem::path& source,
    std::span<const std::string> build_options,
    std::span<const std::string> options) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  const auto sh = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh.has_value());
  const auto program = dir / source.stem();
  std::vector<std::string> build = {
      "build", "--top",         "Test", "--cache-dir", (dir / "cache").string(),
      "-o",    program.string()};
  build.insert(build.end(), build_options.begin(), build_options.end());
  build.insert(build.end(), options.begin(), options.end());
  build.push_back(source.string());
  const auto built = RunChildProcess(lyra, build);
  ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;

  const std::vector<std::string> run = {
      "-c",
      std::format("ulimit -s 512 && exec '{}' +wide=f", program.string())};
  const auto ran = RunChildProcess(*sh, run);
  EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
}

}  // namespace

auto ExpectValuesKeptOffTheStack(std::span<const std::string> build_options)
    -> void {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto memory = *tmp_or / "memory.hex";
  std::ofstream(memory) << "a\n5a\n";
  // Lists longer than a frame keeps: numbers, texts, branches and events, each
  // naming its own position.
  std::string formats;
  std::string arguments;
  std::string printed;
  std::string text_formats;
  std::string texts;
  std::string branches;
  std::string events;
  for (int i = 0; i < kManyParts; ++i) {
    const std::string_view separator = i == 0 ? "" : ", ";
    formats += "%0d";
    arguments += std::format("{}{}", separator, i);
    printed += std::to_string(i);
    text_formats += "%s";
    texts += std::format("{}text_of({})", separator, i);
    branches += std::format("#1 many_branched[{}] = 1;\n", i);
    events += std::format("{}posedge many_ticks[{}]", separator, i);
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
  std::string elements;
  for (int i = 0; i < kManyLocals; ++i) {
    elements += std::format("{}one << {}", i == 0 ? "" : ", ", i);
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
  replace("MANY_PARTS", std::to_string(kManyParts));
  replace("MANY_TEXT_FORMATS", text_formats);
  replace("MANY_TEXTS", texts);
  replace("MANY_BRANCHES", branches);
  replace("MANY_EVENTS", events);
  replace("MANY_LOCALS", many_locals);
  replace("MANY_ENDS", many_ends);
  replace("MANY_LAST", std::format("p{}", kManyLocals - 1));
  replace("MANY_DISCARDS", discards);
  replace("FEW_LOCALS", few_locals);
  replace("FEW_ENDS", few_ends);
  replace("ELEMENT_COUNT", std::to_string(kManyLocals));
  replace("ELEMENT_LIST", elements);
  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << design;
  const auto foreign = *tmp_or / "foreign.c";
  std::ofstream(foreign) << kForeignArrays;
  const std::array<std::string, 2> linked = {"--dpi-link", foreign.string()};
  ExpectRunsOnASmallStack(*tmp_or, src, build_options, linked);

  const auto exchanged = *tmp_or / "exchanged.sv";
  std::ofstream(exchanged) << kExchangedValuesPastTheStack;
  const std::array<std::string, 1> coalesced = {"--coalesce-comb-updates"};
  ExpectRunsOnASmallStack(*tmp_or, exchanged, build_options, coalesced);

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

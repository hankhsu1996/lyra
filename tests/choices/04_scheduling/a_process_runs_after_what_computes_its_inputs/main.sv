// The standard leaves the order of the processes one change wakes open
// (LRM 4.7), so a process that reads both the changed value and what another
// woken process computes from it may run before that process, read the old
// value, and run again once the new one lands. Lyra runs a process that one
// change reaches along two ways, one through more processes than the other,
// after every process writing what it reads, wherever in the design each is,
// so each of the readers here runs once for the change, though every one is
// written before its writer and begins its wait first. The writer is a
// continuous assignment, an `always_comb`, a procedure that writes through a
// function of the module, a continuous assignment to a net, a pair inside a
// generate block, an `always_latch`, a procedure writing the actual of a
// function's `output` formal, a gate, and an `initial` procedure waiting at
// the head of its loop; the two are apart, the writer in the module and the
// reader in a generate block, and the other way round; and one reader waits
// on a list it names.
//
// A net several names reach is one storage (LRM 10.11, 23.3.3.7), so the
// writer may drive one name of it and the reader wait on another: a child's
// output port joined to part of the module's net and driven bit by bit, a
// child's whole output port, the module's net read in a child through an input
// port, an alias, a net of an unpacked structure driven member by member in a
// child, part of a net reached through an inout port, a net reached through
// two levels of ports, a net whose one driver carries a variable, part of the
// module's net read in a child through an inout port, part of the module's net
// read two levels of ports down, and an element of a net of an unpacked array
// written by a slice. Each such writer computes from `a` and from `s`, which
// two processes compute from `a` before it, so the writer is itself one that
// runs after what computes its inputs, and its reader has to follow it the
// whole way.
//
// Each reader counts its runs in a variable of its own, through a function, so
// the count is no part of what its `@*` waits for (LRM 9.4.2.2) and no reader
// reads what another writes.
//
// Two processes that each read what the other writes wake each other in any
// order, and still settle on the value the loop holds. A reader whose one
// writer is in such a loop, which runs that writer twice, each time changing
// what the reader reads, still runs once, after the loop has settled; and so
// does one whose one writer is a continuous assignment reading what it writes,
// which its own write runs again, and one reading a net that two continuous
// assignments of whole variables drive, one of them written by such a loop.
//
// A variable written whole reaches a reader waiting on part of it, beside
// another waiting on another part.
//
// A program's continuous assignments run in the Reactive region and are taken
// in the same order: the reader there computes the same value from its two
// inputs before and after the change, so it never changes, which it would
// twice had it run before its writer.
program reactive_pair;
  logic pa = 0;
  wire pc, pd;
  int changes = 0;

  assign pd = pc ^ pa;
  assign pc = ~pa;

  initial forever @(pd) changes++;
  initial begin
    #1 pa = 1;
    #1;
    if (pd !== 1'b1) $fatal(1, "the program's reader computed %b, expected 1", pd);
    if (changes != 0)
      $fatal(1, "the program's reader changed %0d times, expected none", changes);
  end
endprogram

module drives_bits (
    input logic a,
    input logic s,
    output wire [1:0] o
);
  assign o[0] = ~(s & a);
  assign o[1] = a;
endmodule

module drives_whole (
    input  logic a,
    input  logic s,
    output wire  o
);
  assign o = ~(s & a);
endmodule

module reads_input (
    input logic a,
    input wire  c
);
  int runs = 0;
  logic d;

  function automatic void ran();
    runs++;
  endfunction

  always @* begin
    d = c ^ a;
    ran();
  end
endmodule

typedef struct {
  logic x;
  logic y;
} pair_t;

module drives_pair (
    input logic a,
    input logic s,
    output wire pair_t o
);
  assign o.x = ~(s & a);
  assign o.y = a;
endmodule

module drives_inout (
    input logic a,
    input logic s,
    inout wire  c
);
  assign c = ~(s & a);
endmodule

module passes_bits (
    input logic a,
    input logic s,
    output wire [3:0] m
);
  drives_bits leaf (
      .a(a),
      .s(s),
      .o(m[2:1])
  );
endmodule

module reads_inout (
    input logic a,
    inout wire  c
);
  int runs = 0;
  logic d;

  function automatic void ran();
    runs++;
  endfunction

  always @* begin
    d = c ^ a;
    ran();
  end
endmodule

module passes_down (
    input logic a,
    input wire [3:0] m
);
  reads_input leaf (
      .a(a),
      .c(m[2])
  );
endmodule

module reads_nibble (
    input logic a,
    input wire [3:0] c
);
  int runs = 0;
  logic d;

  function automatic void ran();
    runs++;
  endfunction

  always @* begin
    d = c[0] ^ a;
    ran();
  end
endmodule

module Top;
  logic a = 0;
  int runs0 = 0, runs1 = 0, runs2 = 0, runs3 = 0, runs4 = 0, runs5 = 0;
  int runs6 = 0, runs7 = 0, runs8 = 0, runs9 = 0, runs10 = 0, runs11 = 0;
  int runs12 = 0, runs13 = 0, runs15 = 0, runs16 = 0, runs17 = 0, runs18 = 0;
  int runs19 = 0, runs23 = 0, runs24 = 0, runs25 = 0, runs26 = 0, runs27 = 0;

  function automatic void ran0();
    runs0++;
  endfunction
  function automatic void ran1();
    runs1++;
  endfunction
  function automatic void ran2();
    runs2++;
  endfunction
  function automatic void ran3();
    runs3++;
  endfunction
  function automatic void ran4();
    runs4++;
  endfunction
  function automatic void ran5();
    runs5++;
  endfunction
  function automatic void ran6();
    runs6++;
  endfunction
  function automatic void ran7();
    runs7++;
  endfunction
  function automatic void ran8();
    runs8++;
  endfunction
  function automatic void ran9();
    runs9++;
  endfunction
  function automatic void ran10();
    runs10++;
  endfunction
  function automatic void ran11();
    runs11++;
  endfunction
  function automatic void ran12();
    runs12++;
  endfunction
  function automatic void ran13();
    runs13++;
  endfunction
  function automatic void ran15();
    runs15++;
  endfunction
  function automatic void ran16();
    runs16++;
  endfunction
  function automatic void ran17();
    runs17++;
  endfunction
  function automatic void ran18();
    runs18++;
  endfunction
  function automatic void ran19();
    runs19++;
  endfunction
  function automatic void ran23();
    runs23++;
  endfunction
  function automatic void ran24();
    runs24++;
  endfunction
  function automatic void ran25();
    runs25++;
  endfunction
  function automatic void ran26();
    runs26++;
  endfunction
  function automatic void ran27();
    runs27++;
  endfunction

  logic c0, d0;
  always @* begin
    d0 = c0 ^ a;
    ran0();
  end
  assign c0 = ~a;

  logic c1, d1;
  always @* begin
    d1 = c1 ^ a;
    ran1();
  end
  always_comb c1 = ~a;

  logic c2, d2;
  function automatic void set_c2(logic from);
    c2 = ~from;
  endfunction
  always @* begin
    d2 = c2 ^ a;
    ran2();
  end
  always @* set_c2(a);

  wire c3;
  logic d3;
  always @* begin
    d3 = c3 ^ a;
    ran3();
  end
  assign c3 = ~a;

  if (1) begin : block
    logic c4, d4;
    always @* begin
      d4 = c4 ^ a;
      ran4();
    end
    assign c4 = ~a;
  end

  logic c5;
  if (1) begin : reads_in_block
    logic d5;
    always @* begin
      d5 = c5 ^ a;
      ran5();
    end
  end
  assign c5 = ~a;

  logic c6, d6;
  always @* begin
    d6 = c6 ^ a;
    ran6();
  end
  if (1) begin : writes_in_block
    assign c6 = ~a;
  end

  logic c7, d7;
  always @* begin
    d7 = c7 ^ a;
    ran7();
  end
  always_latch c7 = ~a;

  logic c8, d8;
  always @(c8 or a) begin
    d8 = c8 ^ a;
    ran8();
  end
  assign c8 = ~a;

  logic c9, d9;
  function automatic void invert(input logic from, output logic to);
    to = ~from;
  endfunction
  always @* begin
    d9 = c9 ^ a;
    ran9();
  end
  always @* invert(a, c9);

  wire c10;
  logic d10;
  always @* begin
    d10 = c10 ^ a;
    ran10();
  end
  not inverter (c10, a);

  logic c11, d11;
  always @* begin
    d11 = c11 ^ a;
    ran11();
  end
  initial forever @(a) c11 = ~a;

  logic r, s;
  assign r = a;
  assign s = r & a;

  wire [3:0] w12;
  logic d12;
  always @* begin
    d12 = w12[0] ^ a;
    ran12();
  end
  drives_bits bits (
      .a(a),
      .s(s),
      .o(w12[1:0])
  );

  wire  c13;
  logic d13;
  always @* begin
    d13 = c13 ^ a;
    ran13();
  end
  drives_whole whole (
      .a(a),
      .s(s),
      .o(c13)
  );

  wire c14;
  reads_input reader (
      .a(a),
      .c(c14)
  );
  assign c14 = ~(s & a);

  wire c15, c15_alias;
  logic d15;
  alias c15 = c15_alias;
  always @* begin
    d15 = c15 ^ a;
    ran15();
  end
  assign c15_alias = ~(s & a);

  wire pair_t p16;
  logic d16;
  always @* begin
    d16 = p16.x ^ a;
    ran16();
  end
  drives_pair pair16 (
      .a(a),
      .s(s),
      .o(p16)
  );

  wire [2:0] c17;
  logic d17;
  always @* begin
    d17 = c17[0] ^ a;
    ran17();
  end
  drives_inout inout17 (
      .a(a),
      .s(s),
      .c(c17[0])
  );

  wire [7:0] t18;
  logic d18;
  always @* begin
    d18 = t18[3] ^ a;
    ran18();
  end
  passes_bits levels (
      .a(a),
      .s(s),
      .m(t18[5:2])
  );

  logic v19;
  wire c19;
  logic d19;
  always @* begin
    d19 = c19 ^ a;
    ran19();
  end
  assign c19 = v19;
  assign v19 = ~(s & a);

  wire [2:0] c20;
  reads_inout reader20 (
      .a(a),
      .c(c20[1])
  );
  assign c20[1] = ~(s & a);

  wire [7:0] t21;
  passes_down down21 (
      .a(a),
      .m(t21[5:2])
  );
  assign t21[4] = ~(s & a);

  wire [3:0] n22[3];
  reads_nibble reader22 (
      .a(a),
      .c(n22[2])
  );
  assign n22[1:2] = '{{3'b0, ~(s & a)}, {3'b0, ~(s & a)}};

  logic l1, l2;
  always @* l1 = a & l2;
  always @* l2 = a | l1;

  logic b23, c23, d23, e23;
  always @* begin
    b23 = a;
    d23 = c23;
  end
  always @* c23 = b23;
  always @* begin
    e23 = b23 ^ d23;
    ran23();
  end

  logic b24, d24, e24;
  assign {b24, d24} = {a, b24};
  always @* begin
    e24 = b24 ^ d24;
    ran24();
  end

  logic b25, c25, d25, e25;
  logic z25 = 1'bz;
  wire w25;
  always @* begin
    b25 = a;
    d25 = c25 ^ a;
  end
  always @* c25 = b25;
  assign w25 = d25;
  assign w25 = z25;
  always @* begin
    e25 = w25;
    ran25();
  end

  logic [7:0] c26[2];
  logic d26, d27;
  always @* begin
    d26 = c26[0][0] ^ a;
    ran26();
  end
  always @* begin
    d27 = c26[1][3] ^ a;
    ran27();
  end
  assign c26 = '{{8{~a}}, {8{~a}}};

  reactive_pair pair ();

  initial begin
    #1 {runs0, runs1, runs2, runs3, runs4, runs5, runs6} = '0;
    {runs7, runs8, runs9, runs10, runs11} = '0;
    {runs12, runs13, reader.runs, runs15, runs16, runs17, runs18, runs19} = '0;
    {reader20.runs, down21.leaf.runs, reader22.runs, runs23, runs24, runs25} =
        '0;
    {runs26, runs27} = '0;
    a = 1;
    #1;
    if ({d0, d1, d2, d3, block.d4, reads_in_block.d5, d6, d7, d8, d9, d10, d11}
        !== 12'b111111111111)
      $fatal(1, "the readers computed %b, expected 111111111111",
             {d0, d1, d2, d3, block.d4, reads_in_block.d5, d6, d7, d8, d9, d10,
              d11});
    if ({d12, d13, reader.d, d15, d16, d17, d18, d19, reader20.d, down21.leaf.d,
         reader22.d} !== 11'b11111111111)
      $fatal(1, "the readers of another name computed %b, expected 11111111111",
             {d12, d13, reader.d, d15, d16, d17, d18, d19, reader20.d,
              down21.leaf.d, reader22.d});
    if ({runs0, runs1, runs2, runs3, runs4, runs5, runs6, runs7, runs8, runs9,
         runs10, runs11} != {12{32'sd1}})
      $fatal(1,
             "the readers ran %0d %0d %0d %0d %0d %0d %0d %0d %0d %0d %0d %0d times, expected 1 each",
             runs0, runs1, runs2, runs3, runs4, runs5, runs6, runs7, runs8, runs9,
             runs10, runs11);
    if ({runs12, runs13, reader.runs, runs15, runs16, runs17, runs18, runs19,
         reader20.runs, down21.leaf.runs, reader22.runs} != {11{32'sd1}})
      $fatal(1,
             "the readers of another name ran %0d %0d %0d %0d %0d %0d %0d %0d %0d %0d %0d times, expected 1 each",
             runs12, runs13, reader.runs, runs15, runs16, runs17, runs18, runs19,
             reader20.runs, down21.leaf.runs, reader22.runs);
    if ({l1, l2} !== 2'b11)
      $fatal(1, "the loop settled on %b, expected 11", {l1, l2});
    if (e23 !== 1'b0 || runs23 != 1)
      $fatal(1,
             "the reader after the loop computed %b in %0d runs, expected 0 in 1",
             e23, runs23);
    if (e24 !== 1'b0 || runs24 != 1)
      $fatal(1,
             "the reader after the assignment reading itself computed %b in %0d runs, expected 0 in 1",
             e24, runs24);
    if (e25 !== 1'b0 || runs25 != 1)
      $fatal(1,
             "the reader of the net two variables drive computed %b in %0d runs, expected 0 in 1",
             e25, runs25);
    if ({d26, d27} !== 2'b11 || runs26 != 1 || runs27 != 1)
      $fatal(1,
             "the readers of parts of a variable written whole computed %b in %0d and %0d runs, expected 11 in 1 each",
             {d26, d27}, runs26, runs27);
    $display("All checks passed");
  end
endmodule

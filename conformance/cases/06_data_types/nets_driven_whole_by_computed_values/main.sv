// A continuous assignment drives its net with the value of its right-hand side,
// evaluated again whenever an operand changes (LRM 10.3.2), whatever the net's
// type: a vector of any width, an unpacked structure or an unpacked array (LRM
// 6.7.1). A net nothing else drives shows that value bit for bit, unknown and
// high-impedance bits included (LRM 6.6.1), except where its net type gives an
// undriven bit a value of its own (LRM 6.6.5) or holds the last one (LRM
// 6.6.4). Beside other drivers each bit resolves by the strength and value of
// all of them (LRM 28.12), whether they drive the whole net or part of it and
// wherever the net is joined to another (LRM 23.3.3.7). What waits on part of
// the net sees an event only where that part changes (LRM 9.4.2). A force
// overrides the drivers until it is released, when the net shows what they give
// by then (LRM 10.6.2), and a delay on the assignment is the time from an
// operand's change to the net's (LRM 10.3.3). A concatenation of nets as the
// target drives each of them (LRM 10.3.2, Table 10-1), and an input port of net
// type is driven by the expression connected to it (LRM 23.3.3).
typedef struct {
  logic [3:0] tag;
  logic [99:0] payload;
} frame_t;

module Follower (
    inout wire [3:0] shared
);
  logic [3:0] own = 4'bzzzz;
  assign shared = own | 4'b0000;
endmodule

typedef union {
  logic [39:0] word;
  logic [7:0]  low;
} cell_t;

module Taker (
    input wire [11:0] in
);
endmodule

module Top;
  logic [3:0] a = 4'b0000, b = 4'b0000;
  logic [99:0] w = '0;

  wire [3:0] either;
  wire [99:0] flipped;
  assign either = a | b;
  assign flipped = ~w;

  wire frame_t frame;
  assign frame = '{a ^ b, w + 100'd1};
  int tag_changes = 0, payload_changes = 0;
  always @(frame.tag) tag_changes++;
  always @(frame.payload) payload_changes++;

  wire logic [3:0] rows[2];
  assign rows = '{a & b, a};

  // A conditional operator is what gives a z bit out of an expression.
  logic on = 1'b1;
  wire [3:0] gated;
  tri1 [3:0] pulled;
  trireg [3:0] kept;
  assign gated = on ? a : 4'bzzzz;
  assign pulled = on ? a : 4'bzzzz;
  assign kept = on ? a : 4'bzzzz;

  wire unequal;
  assign (strong0, strong1) unequal = on ? a[1] : 1'bz;
  assign (weak0, weak1) unequal = ~a[1];

  wire [19:0] five;
  wire [39:0] ten;
  assign five = {5{a}};
  assign ten = {10{a}};
  Taker taker (.in({a, b, a}));

  cell_t first_cell, second_cell;
  wire cell_t picked;
  assign picked = on ? first_cell : second_cell;

  wire [3:0] with_part;
  assign with_part = a | 4'b0000;
  assign with_part[1:0] = b[1:0];

  wire frame_t frame_with_member;
  assign frame_with_member = '{a, w};
  assign frame_with_member.tag = b;

  wire [3:0] joined;
  assign joined = a ^ 4'b0000;
  Follower follower (.shared(joined));

  wire [3:0] upper, lower;
  assign {upper, lower} = {a, b} + 8'd1;

  wire [3:0] late;
  assign #5 late = a + b;

  logic [3:0] seen_late;
  int tags, payloads;

  initial begin
    first_cell.word = 40'h12_3456_789a;
    second_cell.word = 40'hfe_dcba_9876;
    #1;
    if (picked.word !== 40'h12_3456_789a || picked.low !== 8'h9a)
      $fatal(1, "picked was %h %h, expected 123456789a 9a", picked.word,
             picked.low);
    if (either !== 4'b0000) $fatal(1, "either was %b, expected 0000", either);
    if (flipped !== '1) $fatal(1, "flipped was %h, expected all ones", flipped);
    if (frame.tag !== 4'b0000 || frame.payload !== 100'd1)
      $fatal(1, "frame was %b %h, expected 0000 1", frame.tag, frame.payload);
    #9;
    if (late !== 4'b0000) $fatal(1, "late was %b, expected 0000", late);

    // Unknown and high-impedance operands.
    tags = tag_changes;
    payloads = payload_changes;
    a = 4'b01xz;
    #1;
    if (either !== 4'b01xx) $fatal(1, "either was %b, expected 01xx", either);
    if (rows[0] !== 4'b0000 || rows[1] !== 4'b01xz)
      $fatal(1, "rows were %b %b, expected 0000 01xz", rows[0], rows[1]);
    if (five !== {5{4'b01xz}}) $fatal(1, "five was %b, expected 01xz x5", five);
    if (ten !== {10{4'b01xz}}) $fatal(1, "ten was %b, expected 01xz x10", ten);
    if (taker.in !== 12'b01xz_0000_01xz)
      $fatal(1, "taker.in was %b, expected 01xz000001xz", taker.in);
    if (gated !== 4'b01xz) $fatal(1, "gated was %b, expected 01xz", gated);
    if (pulled !== 4'b01x1) $fatal(1, "pulled was %b, expected 01x1", pulled);
    if (kept !== 4'b01x0) $fatal(1, "kept was %b, expected 01x0", kept);
    if (tag_changes !== tags + 1 || payload_changes !== payloads)
      $fatal(1, "a new tag was %0d tag and %0d payload changes, expected 1 0",
             tag_changes - tags, payload_changes - payloads);

    // Only the other member of the structure moves.
    a = 4'b0011;
    w[99] = 1'b1;
    #1;
    tags = tag_changes;
    payloads = payload_changes;
    w[70] = 1'b1;
    #1;
    if (frame.payload !== {2'b10, 27'd0, 1'b1, 70'd1})
      $fatal(1, "frame.payload was %h", frame.payload);
    if (tag_changes !== tags || payload_changes !== payloads + 1)
      $fatal(1, "a new payload was %0d tag and %0d payload changes, expected 0 1",
             tag_changes - tags, payload_changes - payloads);
    if (flipped !== {2'b01, {27{1'b1}}, 1'b0, {70{1'b1}}})
      $fatal(1, "flipped was %h", flipped);

    // Beside other drivers, of the whole net and of part of it.
    b = 4'b0101;
    #1;
    if (unequal !== 1'b1) $fatal(1, "unequal was %b, expected 1", unequal);
    if (with_part !== 4'b00x1)
      $fatal(1, "with_part was %b, expected 00x1", with_part);
    if (frame_with_member.tag !== 4'b0xx1 || frame_with_member.payload !== w)
      $fatal(1, "frame_with_member was %b %h, expected 0xx1 %h",
             frame_with_member.tag, frame_with_member.payload, w);
    if (joined !== 4'bxxxx) $fatal(1, "joined was %b, expected xxxx", joined);
    follower.own = 4'b0110;
    #1;
    if (joined !== 4'b0x1x) $fatal(1, "joined was %b, expected 0x1x", joined);
    if ({upper, lower} !== 8'b0011_0110)
      $fatal(1, "{upper, lower} was %b, expected 00110110", {upper, lower});

    // The drivers let go.
    on = 1'b0;
    #1;
    if (gated !== 4'bzzzz) $fatal(1, "gated was %b, expected zzzz", gated);
    if (pulled !== 4'b1111) $fatal(1, "pulled was %b, expected 1111", pulled);
    if (kept !== 4'b0011) $fatal(1, "kept was %b, expected 0011", kept);
    if (unequal !== 1'b0) $fatal(1, "unequal was %b, expected 0", unequal);
    if (picked.word !== 40'hfe_dcba_9876)
      $fatal(1, "picked was %h, expected fedcba9876", picked.word);

    // Forced, the net keeps its driver's changes to itself.
    force either = 4'b1010;
    force frame = '{4'b1111, w};
    #1;
    a = 4'b1000;
    #1;
    if (either !== 4'b1010) $fatal(1, "either was %b, expected 1010", either);
    if (frame.tag !== 4'b1111)
      $fatal(1, "frame.tag was %b, expected 1111", frame.tag);
    release either;
    release frame;
    #1;
    if (either !== 4'b1101) $fatal(1, "either was %b, expected 1101", either);
    if (frame.tag !== 4'b1101)
      $fatal(1, "frame.tag was %b, expected 1101", frame.tag);

    #10;
    if (late !== 4'b1101) $fatal(1, "late was %b, expected 1101", late);
    b = 4'b0000;
    #3 seen_late = late;
    #3;
    if (seen_late !== 4'b1101)
      $fatal(1, "late was %b before its delay, expected 1101", seen_late);
    if (late !== 4'b1000) $fatal(1, "late was %b, expected 1000", late);
    $display("All checks passed");
  end
endmodule

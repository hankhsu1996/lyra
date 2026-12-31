// A process triggered by a change does what its statements say of the values its
// inputs then have (LRM 9.4.2, 12.4, 12.5, 12.7). An input may matter to the
// result at one value of another and not at the next: an item a case does not
// select, a bit another vector masks, a branch not taken. Each input here moves
// many times while it does not matter, and has to show at once when it does.
interface Gate;
  logic en = 1'b0, d = 1'b0, y = 1'b0;
  always @(en or d) y = en & d;
endinterface

module Merge #(parameter logic [3:0] MASK = 4'd0) (
    input logic [3:0] a, b,
    output logic [3:0] y
);
  assign y = (MASK & a) | (~MASK & b);
endmodule

module Masked (input logic clk, en, output logic y);
  assign y = clk & en;
endmodule

module WritesThrough (input logic clk, en, ref logic [7:0] lent);
  always @(clk or en) begin
    lent[2] = clk & en;
    Top.parts.by_two_names[2] = clk & en;
  end
endmodule

// Waits by one name for the variable it writes a bit of by another.
module ReadsBack (input logic en, ref logic [7:0] lent);
  always @(en or lent) Top.parts.renamed[0] = en & lent[4];
endmodule

// Processes that each write a part of one variable, 0 whatever the clock does
// while its enable is 0. What one wrote stands until another writer changes it,
// and the next change of the clock then has the process write it again, whoever
// the writer was and whatever else of the variable changed.
module Parts;
  logic clk = 1'b0;
  logic [7:0] en = 8'd0;

  logic [7:0] bits, crossing, connected, read_back, by_two_names, renamed;
  logic elements[4];
  logic [3:0] nested[2];
  logic [1:0] deep[1][1][1][1][1][1][2];
  logic [199:0] wide;
  struct packed {logic a, b; logic [1:0] c;} fields;
  struct {logic a; logic [3:0] b;} members;

  for (genvar i = 0; i < 8; i++) begin : each_bit
    always @(clk or en) bits[i] = clk & en[i];
    Masked masked (clk, en[i], connected[i]);
  end
  always @(clk or en) crossing[5:2] = {4{clk}} & en[3:0];
  always @(clk or en) crossing[7:4] = {4{clk}} & en[3:0];
  for (genvar i = 0; i < 4; i++) begin : each_element
    always @(clk or en) elements[i] = clk & en[i];
    always @(clk or en) nested[0][i] = clk & en[i];
    always @(clk or en) nested[1][i] = clk & en[i];
    // Waits for all of the variable it writes a bit of.
    always @(clk or en or read_back)
      read_back[i] = clk & en[i] & (read_back[7:4] == 4'd3);
  end
  for (genvar i = 0; i < 2; i++) begin : each_deep
    always @(clk or en) deep[0][0][0][0][0][0][0][i] = clk & en[i];
  end
  always @(clk or en) fields.a = clk & en[0];
  always @(clk or en) fields.c = {2{clk}} & en[1:0];
  always @(clk or en) members.a = clk & en[0];
  always @(clk or en) members.b[2] = clk & en[1];
  always @(clk or en) wide[190:60] = {131{clk}} & {131{en[0]}};
  // One process writes several parts of one variable, and another the part an
  // index places as it runs (LRM 11.5.1).
  logic [7:0] several, indexed;
  logic [2:0] at = 3'd5;
  always @(clk or en) begin
    several[1:0] = {2{clk}} & en[1:0];
    several[5] = clk & en[2];
  end
  always @(clk or en or at) indexed[at] = clk & en[3];
  // One process may also write an element its array does not have, which writes
  // nothing (LRM 7.4.5).
  logic [3:0] beside;
  logic [3:0] array[] = new[2];
  always @(clk or en) begin
    beside = {4{clk & en[0]}};
    if (en[7]) array[64'h1_0000_0000] = 4'd1;
  end
  WritesThrough through (clk, en[2], by_two_names);
  ReadsBack reads_back (en[0], renamed);

  task automatic One(string name, logic [199:0] got, expected);
    if (got !== expected)
      $fatal(1, "%s was %h, expected %h", name, got, expected);
  endtask

  // Every process runs over and over and gives what it gave.
  task automatic Settle();
    for (int v = 0; v < 12; v++) begin
      #1 clk = ~clk;
      #1 read_back[7:4] = 4'(v);
      renamed[7:4] = 4'(v);
      several[7] = v[0];
      indexed[7] = v[0];
    end
    #1;
  endtask

  // The clock moves, and each process gives what its enable says.
  task automatic Follows();
    clk = ~clk;
    #1;
    One("bits", bits, {8{clk}} & en);
    One("connected", connected, {8{clk}} & en);
    One("crossing", crossing[7:6], {2{clk}} & en[3:2]);
    One("crossing", crossing[3:2], {2{clk}} & en[1:0]);
    for (int i = 0; i < 4; i++) One("elements", elements[i], clk & en[i]);
    foreach (nested[i]) One("nested", nested[i], {4{clk}} & en[3:0]);
    for (int i = 0; i < 2; i++)
      One("deep", deep[0][0][0][0][0][0][0][i], clk & en[i]);
    One("wide", wide[190:60], {131{clk & en[0]}});
    One("fields", {fields.a, fields.c}, {3{clk}} & {en[0], en[1:0]});
    One("members", {members.a, members.b[2]}, {2{clk}} & {en[0], en[1]});
    One("by two names", by_two_names[2], clk & en[2]);
    One("several", {several[5], several[1:0]}, {3{clk}} & en[2:0]);
    One("indexed", indexed[at], clk & en[3]);
    One("beside", beside, {4{clk & en[0]}});
  endtask

  task automatic Run();
    for (int round = 0; round < 6; round++) begin
      Settle();
      // Another writer in the part of one process and beside those of others.
      bits[3] = 1'b1;
      crossing[4] = 1'b1;
      elements[2] = 1'b1;
      nested[1][2] = 1'b1;
      deep[0][0][0][0][0][0][0:0] = '{2'b10};
      wide[100] = 1'b1;
      fields.c = 2'd3;
      members.b[2] = 1'b1;
      by_two_names[2] = 1'b1;
      read_back[2] = 1'b1;
      renamed[0] = 1'b1;
      several[round % 2 == 0 ? 5 : 0] = 1'b1;
      indexed[at] = 1'b1;
      array = '{4'(round + 1), 4'd9};
      beside = 4'd9;
      #1;
      One("array written", {array[0], array[1]}, {4'(round + 1), 4'd9});
      One("beside written", beside, 4'd9);
      One("several written", $countones(several[5:0] & 6'b100011), 1);
      One("indexed written", indexed[at], 1'b1);
      One("bits written", bits, 8'h08);
      One("elements written", elements[2], 1'b1);
      One("nested written", nested[1], 4'b0100);
      One("deep written", deep[0][0][0][0][0][0][0][1], 1'b1);
      One("wide written", wide[190:60], 131'd1 << 40);
      One("fields written", fields.c, 2'd3);
      One("members written", members.b[2], 1'b1);
      One("by two names written", by_two_names[2], 1'b1);
      // Its process waits for the change that wrote it.
      One("read back", read_back[3:0], 4'd0);
      One("renamed", renamed[0], 1'b0);
      Follows();

      Settle();
      bits = 8'hff;
      elements = '{default: 1'b1};
      members.b = 4'hf;
      #1 One("bits written whole", bits, 8'hff);
      Follows();

      Settle();
      bits[6] <= 1'b1;
      #1 One("bits written later", bits, 8'h40);
      Follows();

      Settle();
      force bits = 8'hf0;
      force connected = 8'h04;
      #1 clk = ~clk;
      #1 One("bits forced", bits, 8'hf0);
      One("connected forced", connected, 8'h04);
      release bits;
      release connected;
      #1 One("connected released", connected, 8'd0);
      Follows();

      Settle();
      en = 8'h0a;
      #1 Follows();
      Follows();
      en = 8'd0;
      #1 Follows();
    end
  endtask
endmodule

module Top;
  Parts parts ();

  logic [1:0] mode = 2'd2;
  logic en = 1'b0;
  logic [3:0] a = 4'd0, b = 4'd0;

  logic [3:0] held;
  always @(mode or a)
    case (mode)
      2'd0: held = a;
      2'd1: held = ~a;
    endcase

  logic [3:0] matched;
  always_comb
    casez ({en, mode})
      3'b1?0: matched = a;
      3'b1?1: matched = b;
      default: matched = 4'd9;
    endcase

  logic odd;
  always_comb begin
    odd = 1'b0;
    if (en)
      for (int i = 0; i < 4; i++) odd ^= a[i];
  end

  logic [3:0] masked, joined;
  assign masked = a & b;
  assign joined = a | b;

  // A variable that starts afresh at each run: what the branch leaves out of it
  // shows as much as what it puts in.
  logic [3:0] fresh;
  always @(en or a) begin
    automatic logic [3:0] kept = 4'd3;
    if (en) kept = a;
    fresh = kept;
  end

  logic [3:0] nested;
  always @(en or mode or a or b)
    if (en) begin
      if (mode[0]) nested = a;
      else nested = b;
    end

  // What a genvar, a parameter and a local parameter settle is settled in each
  // block for good (LRM 6.20, 27.4), so an input may matter in one block and
  // never in another.
  localparam logic [3:0] LOW = 4'b0011;
  logic [3:0] by_index[4], by_branch[4], by_parameter[4], by_bound[4];
  for (genvar i = 0; i < 4; i++) begin : block
    assign by_index[i] = a & {4{b[i]}} & {4{i != 2}};
    always_comb
      if (i > 1) by_branch[i] = a & LOW;
      else by_branch[i] = en ? b : 4'(i);
    Merge #(.MASK(4'(i * 5))) merge (a, b, by_parameter[i]);
    // The bounds are those of the part each block selects (LRM 11.5.1, 20.7).
    assign by_bound[i] = {4{$low(a[i % 3 +: 2]) == 1}} & b;
    logic [3:0] rewritten;
    always @(a) rewritten = a & {4{i > 1}};
  end

  // Waits for what it writes, which another process writes too.
  logic own = 1'b0;
  always @(en or own) own = en & own;

  Gate gate ();
  virtual Gate handle = gate;

  // Waited on by others, so that a process that was not run shows.
  logic [3:0] shown_held, shown_masked, shown_joined, shown_fresh, shown_nested;
  logic [3:0] shown_matched;
  logic shown_odd, shown_gate;
  assign shown_held = held;
  assign shown_matched = matched;
  assign shown_odd = odd;
  assign shown_masked = masked;
  assign shown_joined = joined;
  assign shown_fresh = fresh;
  assign shown_nested = nested;
  assign shown_gate = gate.y;

  logic [3:0] expected_held = 'x, expected_nested = 'x;

  task automatic One(string name, logic [3:0] got, expected);
    if (got !== expected)
      $fatal(1, "%s was %b, expected %b, at mode %b, en %b, a %b, b %b", name,
             got, expected, mode, en, a, b);
  endtask

  task automatic Step(logic [1:0] mode_to, logic en_to, logic [3:0] a_to, b_to);
    mode = mode_to;
    en = en_to;
    a = a_to;
    b = b_to;
    #1;
    if (mode_to === 2'd0) expected_held = a_to;
    if (mode_to === 2'd1) expected_held = ~a_to;
    if (en_to === 1'b1) expected_nested = mode_to[0] === 1'b1 ? a_to : b_to;
    One("held", shown_held, expected_held);
    One("matched", shown_matched,
        en_to === 1'b1 ? (mode_to[0] === 1'b1 ? b_to : a_to) : 4'd9);
    One("odd", {3'd0, shown_odd}, {3'd0, en_to === 1'b1 ? ^a_to : 1'b0});
    One("masked", shown_masked, a_to & b_to);
    One("joined", shown_joined, a_to | b_to);
    One("fresh", shown_fresh, en_to === 1'b1 ? a_to : 4'd3);
    One("nested", shown_nested, expected_nested);
  endtask

  // Every input moves and is back before time goes on, over and over, so that
  // what each process gives is what it gave; then one of them moves for good.
  // A target that keeps its value may have been given one in between.
  task automatic Settled();
    #1;
    One("matched", shown_matched,
        en === 1'b1 ? (mode[0] === 1'b1 ? b : a) : 4'd9);
    One("odd", {3'd0, shown_odd}, {3'd0, en === 1'b1 ? ^a : 1'b0});
    One("masked", shown_masked, a & b);
    One("joined", shown_joined, a | b);
    One("fresh", shown_fresh, en === 1'b1 ? a : 4'd3);
    for (int i = 0; i < 4; i++) begin
      automatic logic [3:0] mask = 4'(i * 5);
      One("by_index", by_index[i], i == 2 ? 4'd0 : a & {4{b[i]}});
      One("by_branch", by_branch[i], i > 1 ? a & 4'b0011 : en ? b : 4'(i));
      One("by_parameter", by_parameter[i], (mask & a) | (~mask & b));
      One("by_bound", by_bound[i], i == 1 ? b : 4'd0);
    end
  endtask

  task automatic Waver(logic [10:0] at, moved);
    {mode, en, a, b} = at;
    Settled();
    repeat (24) begin
      {mode, en, a, b} = ~at;
      {mode, en, a, b} = at;
      Settled();
    end
    {mode, en, a, b} = moved;
    Settled();
  endtask

  task automatic Through(logic en_to, d_to);
    handle.en = en_to;
    handle.d = d_to;
    #1;
    One("gate", {3'd0, shown_gate}, {3'd0, en_to & d_to});
  endtask

  initial begin
    #1;
    // Every input moves once, so that each process waiting for one has run.
    Step(2'd1, 1'b1, 4'd5, 4'd10);
    for (int unsigned round = 0; round < 4; round++) begin
      // One input moves alone, over and over, at each value of the others.
      for (int unsigned at = 0; at < 8; at++) begin
        automatic logic [1:0] at_mode = at[1:0];
        for (int v = 0; v < 6; v++)
          Step(at_mode, at[2], 4'(v * 5), 4'd0);
        for (int v = 0; v < 6; v++)
          Step(at_mode, at[2], 4'd0, 4'(v * 3));
        for (int v = 0; v < 6; v++)
          Step(at_mode, at[2], 4'd15, 4'(v * 7));
        for (int v = 0; v < 6; v++)
          Step(at_mode, at[2], 4'(v * 11), 4'b0101);
      end
      // The one that chooses moves, over and over, beside inputs that stay.
      for (int v = 0; v < 12; v++) Step(2'(v), v[2], 4'd6, 4'd12);
      for (int v = 0; v < 6; v++) Step(2'd3, v[0], 4'd6, 4'd6);
      for (int v = 0; v < 6; v++) Step({1'b0, v[0]}, 1'b1, 4'd6, 4'd6);
      // With bits not known.
      Step(2'd0, 1'b1, 4'b0x1z, 4'b0000);
      Step(2'd0, 1'b1, 4'b0x1z, 4'b1111);
      Step(2'd1, 1'b1, 4'b1x0x, 4'bx0x1);
      Step(2'bx0, 1'b0, 4'b1111, 4'bx0x1);
      Step(2'bx0, 1'b0, 4'b0000, 4'bx0x1);
      Step(2'd2, 1'bx, 4'b0110, 4'b0011);
      Step(2'd2, 1'bx, 4'b0111, 4'b0011);
      Step(2'd1, 1'b1, 4'b0111, 4'b0011);
    end

    for (int at = 0; at < 8; at++) begin
      automatic logic [2:0] chosen = 3'(at);
      Waver({chosen, 4'd5, 4'd12}, {chosen ^ 3'b001, 4'd5, 4'd12});
      Waver({chosen, 4'd5, 4'd12}, {chosen ^ 3'b010, 4'd5, 4'd12});
      Waver({chosen, 4'd5, 4'd12}, {chosen, 4'd10, 4'd12});
      Waver({chosen, 4'd5, 4'd12}, {chosen, 4'd5, 4'd3});
      Waver({chosen, 4'b1111, 4'bxxxx}, {chosen, 4'b0000, 4'bxxxx});
      Waver({chosen, 4'bxxxx, 4'b1111}, {chosen, 4'bxxxx, 4'b0000});
      Waver({chosen, 4'b0000, 4'bxxxx}, {chosen, 4'b1111, 4'bxxxx});
      Waver({chosen, 4'bxxxx, 4'b0000}, {chosen, 4'bxxxx, 4'b1111});
    end

    en = 1'b0;
    #1;
    repeat (24) begin
      own = 1'b1;
      own = 1'b0;
      #1;
    end
    own = 1'b1;
    #1 One("own", {3'd0, own}, 4'd0);

    // Given 0 whatever its input is, until another writes it.
    for (int round = 0; round < 4; round++) begin
      for (int v = 0; v < 24; v++) #1 a = 4'(v);
      #1 block[1].rewritten = 4'd9;
      #1 One("rewritten by another", block[1].rewritten, 4'd9);
      a = 4'd6;
      #1;
      One("rewritten", block[0].rewritten, 4'd0);
      One("rewritten", block[1].rewritten, 4'd0);
      One("rewritten", block[2].rewritten, 4'd6);
      One("rewritten", block[3].rewritten, 4'd6);
    end

    for (int round = 0; round < 4; round++) begin
      for (int v = 0; v < 6; v++) Through(v[0], 1'b0);
      for (int v = 0; v < 6; v++) Through(1'b0, v[0]);
      for (int v = 0; v < 6; v++) Through(1'b1, v[0]);
      // Written by another, the target is given its value again at the next
      // change of what the process waits for, and not before.
      Through(1'b0, 1'b1);
      Through(1'b0, 1'b0);
      handle.y = 1'b1;
      #1 One("gate written", {3'd0, shown_gate}, 4'd1);
      Through(1'b0, 1'b1);
    end
    parts.Run();
    $display("All checks passed");
  end
endmodule

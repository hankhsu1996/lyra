// A variable or a net a continuous assignment or a port connection drives is an
// object of its own (LRM 10.3, 23.3.3), however many others the same object
// drives beside it. A force of one overrides it alone, and what that one drives
// in turn follows the forced value as it follows any other (LRM 10.6.2); its
// siblings and the object driving it go on as they were. A force of part of a
// net leaves the rest of it to its driver. A release gives the name what
// drives it then, which is a forced value where the object driving it is
// itself forced. All of it holds however often a name has been forced and
// released before, and however many changes of the driving object came since.
//
// Three copies of `Mid` are connected to one variable `a`. In each, `v` and `n`
// are driven by `a`, and `below.v`, `below.n` and `below.m` by `v`, `v` and `n`.
// The steps below each change `a`, or force or release one name of one copy,
// in an order a shift register picks; each lets the design settle and compares
// every name with what the rules above give it. A step changes what a name
// shows at most once, so an event control on it is reached (LRM 9.4.2) exactly
// when what it shows differs from the step before.
module Leaf (
    input var logic [7:0] v,
    input wire [7:0] n,
    input var logic [7:0] m
);
  int changed[3] = '{default: 0};
  always @(v) changed[0]++;
  always @(n) changed[1]++;
  always @(m) changed[2]++;
endmodule

module Mid (
    input var logic [7:0] v,
    input wire [7:0] n
);
  Leaf below (.v(v), .n(v), .m(n));

  int changed[2] = '{default: 0};
  always @(v) changed[0]++;
  always @(n) changed[1]++;

  // What each forced name is forced to, and the low half of one forced only
  // there, each of which its force goes on following.
  logic [7:0] to[5] = '{default: 0};
  logic [3:0] low[5] = '{default: 0};

  task force_name(int kind, bit only_low, logic [7:0] value);
    if (only_low) low[kind] = value[3:0];
    else to[kind] = value;
    case (kind)
      0: force v = to[0];
      1: if (only_low) force n[3:0] = low[1]; else force n = to[1];
      2: force below.v = to[2];
      3: if (only_low) force below.n[3:0] = low[3]; else force below.n = to[3];
      4: force below.m = to[4];
    endcase
  endtask

  task release_name(int kind);
    case (kind)
      0: release v;
      1: release n;
      2: release below.v;
      3: release below.n;
      4: release below.m;
    endcase
  endtask

  function automatic logic [7:0] shown(int kind);
    case (kind)
      0: return v;
      1: return n;
      2: return below.v;
      3: return below.n;
      default: return below.m;
    endcase
  endfunction

  function automatic int changes(int kind);
    return kind < 2 ? changed[kind] : below.changed[kind-2];
  endfunction
endmodule

module Top;
  logic [7:0] a = 8'd1;
  Mid mid0 (.v(a), .n(a));
  Mid mid1 (.v(a), .n(a));
  Mid mid2 (.v(a), .n(a));

  // Three variables each driven by the next, and none by anything else.
  logic [7:0] r0, r1, r2;
  assign r0 = r1;
  assign r1 = r2;
  assign r2 = r0;
  logic [7:0] ring_to = 8'd0;

  // Which positions of each name a force holds, and at which value.
  logic [7:0] held[3][5] = '{default: 0};
  logic [7:0] at[3][5] = '{default: 0};
  logic [7:0] expected[3][5];
  int changes[3][5];
  string names[5] = '{"v", "n", "below.v", "below.n", "below.m"};
  // The name each is driven by, itself where `a` drives it.
  int driver[5] = '{0, 1, 0, 0, 1};

  logic [15:0] picked = 16'hACE1;
  function automatic int pick(int below);
    repeat (5)
      picked = {picked[14:0], picked[15] ^ picked[13] ^ picked[12] ^ picked[10]};
    return int'(picked) % below;
  endfunction

  function automatic logic [7:0] shown(int copy, int kind);
    case (copy)
      0: return mid0.shown(kind);
      1: return mid1.shown(kind);
      default: return mid2.shown(kind);
    endcase
  endfunction

  function automatic int changes_of(int copy, int kind);
    case (copy)
      0: return mid0.changes(kind);
      1: return mid1.changes(kind);
      default: return mid2.changes(kind);
    endcase
  endfunction

  task automatic act(int copy, int kind, bit holds, bit only_low, logic [7:0] value);
    held[copy][kind] = holds ? held[copy][kind] | (only_low ? 8'h0F : 8'hFF) : 8'h00;
    if (holds)
      at[copy][kind] = only_low ? {at[copy][kind][7:4], value[3:0]} : value;
    case (copy)
      0: if (holds) mid0.force_name(kind, only_low, value); else mid0.release_name(kind);
      1: if (holds) mid1.force_name(kind, only_low, value); else mid1.release_name(kind);
      2: if (holds) mid2.force_name(kind, only_low, value); else mid2.release_name(kind);
    endcase
  endtask

  function automatic void check(int step);
    foreach (held[copy, kind]) begin
      automatic logic [7:0] driven = kind < 2 ? a : expected[copy][driver[kind]];
      automatic logic [7:0] now =
          (driven & ~held[copy][kind]) | (at[copy][kind] & held[copy][kind]);
      if (step != 0 && now !== expected[copy][kind]) changes[copy][kind]++;
      expected[copy][kind] = now;
      if (shown(copy, kind) !== now)
        $fatal(1, "step %0d: mid%0d.%s shows %h, expected %h", step, copy, names[kind],
               shown(copy, kind), now);
      if (step == 0) changes[copy][kind] = changes_of(copy, kind);
      if (changes_of(copy, kind) !== changes[copy][kind])
        $fatal(1, "step %0d: mid%0d.%s changed %0d times, expected %0d", step, copy,
               names[kind], changes_of(copy, kind), changes[copy][kind]);
    end
  endfunction

  // Forced as the simulation begins, at once with the drivers' own first
  // evaluation.
  initial begin
    act(1, 0, 1'b1, 1'b0, 8'h55);
    act(2, 1, 1'b1, 1'b0, 8'h66);
    act(2, 2, 1'b1, 1'b0, 8'h77);
    act(0, 3, 1'b1, 1'b1, 8'h08);
  end

  initial begin
    #1;
    check(0);
    for (int step = 1; step <= 600; step++) begin
      automatic int choice = pick(10);
      automatic int copy = pick(3);
      automatic int kind = pick(5);
      if (choice < 6) a = a + 8'd1 + 8'(pick(200));
      else if (choice < 8) act(copy, kind, 1'b0, 1'b0, 8'h00);
      else act(copy, kind, 1'b1, (kind == 1 || kind == 3) && choice == 8, 8'(pick(256)));
      #1;
      check(step);
    end

    repeat (5) begin
      ring_to = ring_to + 8'd1;
      force r1 = ring_to;
      #1;
      if (r0 !== ring_to || r1 !== ring_to || r2 !== ring_to)
        $fatal(1, "with r1 forced to %0d the ring shows %0d %0d %0d", ring_to, r0, r1, r2);
      release r1;
      #1;
      if (r0 !== ring_to || r1 !== ring_to || r2 !== ring_to)
        $fatal(1, "with r1 released from %0d the ring shows %0d %0d %0d", ring_to, r0, r1, r2);
      ring_to = ring_to + 8'd1;
      force r2 = ring_to;
      #1;
      release r2;
      #1;
      if (r0 !== ring_to || r1 !== ring_to || r2 !== ring_to)
        $fatal(1, "with r2 released from %0d the ring shows %0d %0d %0d", ring_to, r0, r1, r2);
    end
    $display("All checks passed");
  end
endmodule

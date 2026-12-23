// A sampled value is what a variable or a net showed in the Preponed region of
// the time slot (LRM 16.5.1), whatever makes it show another value in the slot
// and however often: a change of what drives it, a force of it or of what
// drives it, a release (LRM 10.6.2), or several of them one after another.
//
// Three copies of `Mid` are connected to one variable `a`, each passing its
// ports on to one more, the net to a variable and the variable to a net, since
// two nets a port connects may be merged into one (LRM 23.3.3.7) and one force
// would then be of both. Each slot changes `a`, forces a name or releases one,
// up to four times over in an order a shift register picks, some with the
// design let settle in between and some not. At the end of the slot the
// sampled value of every name is compared with what the name showed at the end
// of the slot before, and what the name shows with what then drives or
// overrides it. Some slots do nothing, so a name is also read long after the
// last thing done to it.
module Leaf (
    input var logic [7:0] v,
    input wire [7:0] n
);
endmodule

module Mid (
    input var logic [7:0] v,
    input wire [7:0] n
);
  Leaf below (.v(n), .n(v));

  logic [7:0] to[4] = '{default: 0};

  task force_name(int kind, logic [7:0] value);
    to[kind] = value;
    case (kind)
      0: force v = to[0];
      1: force n = to[1];
      2: force below.v = to[2];
      3: force below.n = to[3];
    endcase
  endtask

  task release_name(int kind);
    case (kind)
      0: release v;
      1: release n;
      2: release below.v;
      3: release below.n;
    endcase
  endtask

  task automatic look(output logic [7:0] shown[4], output logic [7:0] sampled[4]);
    shown = '{v, n, below.v, below.n};
    sampled[0] = $sampled(v);
    sampled[1] = $sampled(n);
    sampled[2] = $sampled(below.v);
    sampled[3] = $sampled(below.n);
  endtask
endmodule

module Top;
  logic [7:0] a = 8'd1;
  Mid mid0 (.v(a), .n(a));
  Mid mid1 (.v(a), .n(a));
  Mid mid2 (.v(a), .n(a));

  bit held[3][4] = '{default: 0};
  logic [7:0] at[3][4];
  logic [7:0] earlier[3][4];

  logic [15:0] picked = 16'hBEEF;
  function automatic int pick(int below);
    repeat (5)
      picked = {picked[14:0], picked[15] ^ picked[13] ^ picked[12] ^ picked[10]};
    return int'(picked) % below;
  endfunction

  function automatic logic [7:0] expected(int copy, int kind);
    if (held[copy][kind]) return at[copy][kind];
    return kind < 2 ? a : expected(copy, 3 - kind);
  endfunction

  task automatic act(int copy, int kind, bit holds, logic [7:0] value);
    held[copy][kind] = holds;
    at[copy][kind] = value;
    case (copy)
      0: if (holds) mid0.force_name(kind, value); else mid0.release_name(kind);
      1: if (holds) mid1.force_name(kind, value); else mid1.release_name(kind);
      2: if (holds) mid2.force_name(kind, value); else mid2.release_name(kind);
    endcase
  endtask

  initial begin
    #1;
    foreach (earlier[c, k]) earlier[c][k] = expected(c, k);
    #1;
    for (int slot = 0; slot < 600; slot++) begin
      automatic logic [7:0] shown[3][4], sampled[3][4];
      repeat (pick(5)) begin
        automatic int choice = pick(8);
        automatic int copy = pick(3);
        automatic int kind = pick(4);
        if (choice < 4) a = a + 8'd1 + 8'(pick(200));
        else act(copy, kind, choice > 5, 8'(pick(256)));
        if (pick(2) == 0) #0;
      end
      #0;
      mid0.look(shown[0], sampled[0]);
      mid1.look(shown[1], sampled[1]);
      mid2.look(shown[2], sampled[2]);
      foreach (earlier[c, k]) begin
        if (sampled[c][k] !== earlier[c][k])
          $fatal(1, "slot %0d: name %0d of copy %0d sampled as %h, expected %h", slot, k, c,
                 sampled[c][k], earlier[c][k]);
        earlier[c][k] = expected(c, k);
        if (shown[c][k] !== earlier[c][k])
          $fatal(1, "slot %0d: name %0d of copy %0d shows %h, expected %h", slot, k, c,
                 shown[c][k], earlier[c][k]);
      end
      #1;
    end
    $display("All checks passed");
  end
endmodule

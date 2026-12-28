// What a continuous assignment or a port connection drives is an object of its
// own whatever type it is of (LRM 10.3, 23.3.3), so a force of one name of a
// value overrides that name and what it drives, and a release gives it back
// what drives it (LRM 10.6.2), for a value of any type a port can have: a real,
// a string, an unpacked array, a structure, and a vector of many words.
//
// Each `Bench` connects three copies of `Mid` to one variable `a`, each copy
// passing its two ports on to one more, the net to a variable and the variable
// to a net, since two nets a port connects may be merged into one (LRM
// 23.3.3.7) and one force would then be of both. A variable is forced whole
// only where it is singular (LRM 10.6.2), so the copies of an aggregate,
// `NetMid`, have nets for both ports and pass each on through a variable. The
// steps change `a`, or force or release one name of one copy, in an order a
// shift register picks, and compare every name with what drives or overrides
// it.
typedef logic [7:0] bytes_t[3];
typedef struct {
  string s;
  int i;
} record_t;

module Leaf #(
    type T = int
) (
    input var T v,
    input T n
);
endmodule

module Mid #(
    type T = int
) (
    input var T v,
    input T n
);
  Leaf #(T) below (.v(n), .n(v));

  T to[4];

  task force_name(int kind, T value);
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

  function automatic T shown(int kind);
    case (kind)
      0: return v;
      1: return n;
      2: return below.v;
      default: return below.n;
    endcase
  endfunction
endmodule

module NetLeaf #(
    type T = int
) (
    input T v,
    input T n
);
endmodule

module NetMid #(
    type T = int
) (
    input T v,
    input T n
);
  T v_passed, n_passed;
  assign v_passed = v;
  assign n_passed = n;
  NetLeaf #(T) below (.v(n_passed), .n(v_passed));

  T to[4];

  task force_name(int kind, T value);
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

  function automatic T shown(int kind);
    case (kind)
      0: return v;
      1: return n;
      2: return below.v;
      default: return below.n;
    endcase
  endfunction
endmodule

module Bench #(
    type T = int,
    bit SINGULAR = 1'b0,
    string OF = ""
) ();
  // Four values, given before the steps begin.
  T values[4];
  T a;
  if (SINGULAR) begin : copies
    Mid #(T) mid0 (.v(a), .n(a));
    Mid #(T) mid1 (.v(a), .n(a));
    Mid #(T) mid2 (.v(a), .n(a));
  end else begin : copies
    NetMid #(T) mid0 (.v(a), .n(a));
    NetMid #(T) mid1 (.v(a), .n(a));
    NetMid #(T) mid2 (.v(a), .n(a));
  end

  bit held[3][4] = '{default: 0};
  int at[3][4];
  int current = 0;

  logic [15:0] picked = 16'h1D0F;
  function automatic int pick(int below);
    repeat (5)
      picked = {picked[14:0], picked[15] ^ picked[13] ^ picked[12] ^ picked[10]};
    return int'(picked) % below;
  endfunction

  function automatic T shown(int copy, int kind);
    case (copy)
      0: return copies.mid0.shown(kind);
      1: return copies.mid1.shown(kind);
      default: return copies.mid2.shown(kind);
    endcase
  endfunction

  function automatic int expected(int copy, int kind);
    if (held[copy][kind]) return at[copy][kind];
    return kind < 2 ? current : expected(copy, 3 - kind);
  endfunction

  task automatic act(int copy, int kind, bit holds, int value);
    held[copy][kind] = holds;
    at[copy][kind] = value;
    case (copy)
      0: if (holds) copies.mid0.force_name(kind, values[value]); else copies.mid0.release_name(kind);
      1: if (holds) copies.mid1.force_name(kind, values[value]); else copies.mid1.release_name(kind);
      2: if (holds) copies.mid2.force_name(kind, values[value]); else copies.mid2.release_name(kind);
    endcase
  endtask

  task automatic run();
    a = values[0];
    #1;
    for (int step = 0; step < 200; step++) begin
      automatic int choice = pick(8);
      automatic int copy = pick(3);
      automatic int kind = pick(4);
      automatic int value = pick(4);
      if (choice < 4) begin
        current = value;
        a = values[value];
      end else begin
        act(copy, kind, choice > 5, value);
      end
      #1;
      foreach (held[c, k])
        if ((shown(c, k) == values[expected(c, k)]) !== 1'b1)
          $fatal(1, "%s, step %0d: name %0d of copy %0d shows %p, expected %p", OF, step, k, c,
                 shown(c, k), values[expected(c, k)]);
    end
  endtask
endmodule

module Top;
  Bench #(.T(real), .SINGULAR(1'b1), .OF("real")) of_real ();
  Bench #(.T(string), .SINGULAR(1'b1), .OF("string")) of_string ();
  Bench #(.T(bytes_t), .OF("unpacked array")) of_array ();
  Bench #(.T(record_t), .OF("structure")) of_record ();
  Bench #(.T(logic [299:0]), .SINGULAR(1'b1), .OF("wide vector")) of_wide ();

  initial begin
    of_real.values = '{0.5, -1.25, 3.0, 1.0e30};
    of_string.values = '{"", "one", "a string longer than a few words of storage", "two"};
    of_array.values = '{'{1, 2, 3}, '{1, 2, 4}, '{0, 0, 0}, '{9, 2, 3}};
    of_record.values = '{'{"", 0}, '{"one", 1}, '{"one", 2}, '{"another", 1}};
    of_wide.values = '{300'd0, 300'd1, {300{1'b1}}, {1'b1, 299'd0}};
    of_real.run();
    of_string.run();
    of_array.run();
    of_record.run();
    of_wide.run();
    $display("All checks passed");
  end
endmodule

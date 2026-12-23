// `vpi_put_value` with no delay writes the object its handle names (LRM
// 38.34), and a value-change callback is called at each change of the object it
// was placed on (LRM 38.36.1). Where that object is one of several a single
// variable drives, the write changes that one, and what it drives, and leaves
// the others and what drives it alone; and the callback is called for the
// changes of that one alone, whatever the others do. The written object keeps
// the value until what drives it next changes (LRM 10.3.2).
//
// Three copies of `Mid` are connected to one variable `a`, each passing its
// port on to one more. Each step changes `a`, writes, forces or releases one
// variable, or places or removes a callback on one, in an order a shift
// register picks, and changes what a name shows at most once, so a callback on
// it is called exactly when what it shows differs from the step before.
module Leaf (
    input var int v,
    input wire [31:0] n
);
endmodule

module Mid (
    input var int v,
    input wire [31:0] n
);
  Leaf below (.v(v), .n(v));
endmodule

module Top;
  import "DPI-C" context function int put(string name, int number);
  import "DPI-C" context function int watch(string name, int number);
  import "DPI-C" context function int unwatch(int number);
  import "DPI-C" context function int calls(int number);
  import "DPI-C" context function int last(int number);

  int a = 1;
  Mid mid0 (.v(a), .n(a));
  Mid mid1 (.v(a), .n(a));
  Mid mid2 (.v(a), .n(a));

  // Name `4 * copy + kind`, of the kinds `v`, `n`, `below.v` and `below.n`.
  string names[12] = '{
    "Top.mid0.v", "Top.mid0.n", "Top.mid0.below.v", "Top.mid0.below.n",
    "Top.mid1.v", "Top.mid1.n", "Top.mid1.below.v", "Top.mid1.below.n",
    "Top.mid2.v", "Top.mid2.n", "Top.mid2.below.v", "Top.mid2.below.n"
  };
  int expected[12] = '{default: 1};
  int earlier[12];
  int placed[12] = '{default: 0};
  int called[12] = '{default: 0};
  int forced_to = 0;
  bit forced = 1'b0;

  logic [15:0] picked = 16'h7C3D;
  function automatic int pick(int below);
    repeat (5)
      picked = {picked[14:0], picked[15] ^ picked[13] ^ picked[12] ^ picked[10]};
    return int'(picked) % below;
  endfunction

  function automatic int shown(int name);
    case (name)
      0: return mid0.v;
      1: return mid0.n;
      2: return mid0.below.v;
      3: return mid0.below.n;
      4: return mid1.v;
      5: return mid1.n;
      6: return mid1.below.v;
      7: return mid1.below.n;
      8: return mid2.v;
      9: return mid2.n;
      10: return mid2.below.v;
      default: return mid2.below.n;
    endcase
  endfunction

  // `name` shows `value`, and where that is a change, so does what it drives.
  function automatic void give(int name, int value);
    if (expected[name] == value) return;
    expected[name] = value;
    if (name % 4 == 0) begin
      give(name + 2, value);
      give(name + 3, value);
    end
  endfunction

  // The one variable a step forces, the port of the first copy.
  task automatic turn_force(int value);
    if (!forced) begin
      forced_to = value;
      force mid0.v = forced_to;
      give(0, value);
    end else begin
      release mid0.v;
      give(0, a);
    end
    forced = !forced;
  endtask

  initial begin
    #1;
    for (int step = 0; step < 600; step++) begin
      automatic int choice = pick(11);
      automatic int name = pick(12);
      automatic int value = pick(1000);
      earlier = expected;
      if (choice < 4) begin
        a = a + 1 + value;
        for (int top = 0; top < 12; top += 4) begin
          if (top != 0 || !forced) give(top, a);
          give(top + 1, a);
        end
      end else if (choice < 6) begin
        // A net is written by its drivers alone (LRM 6.5), and a write of a
        // forced variable is overridden (LRM 10.6.2).
        if (name % 2 == 0 && !(forced && name == 0)) begin
          if (put(names[name], value) !== 0) $fatal(1, "writing %s was refused", names[name]);
          give(name, value);
        end
      end else if (choice == 6) begin
        turn_force(value);
      end else if (name % 2 == 1) begin
        // A callback is placed on a variable here, never on a net.
      end else if (placed[name] == 0) begin
        if (watch(names[name], name) !== 0) $fatal(1, "a callback on %s was refused", names[name]);
        placed[name] = 1;
      end else begin
        if (unwatch(name) !== 0) $fatal(1, "the callback on %s was not removed", names[name]);
        placed[name] = 0;
      end
      #1;
      foreach (names[n]) begin
        if (shown(n) !== expected[n])
          $fatal(1, "step %0d: %s shows %0d, expected %0d", step, names[n], shown(n),
                 expected[n]);
        if (placed[n] == 1 && expected[n] != earlier[n]) begin
          called[n]++;
          if (last(n) !== expected[n])
            $fatal(1, "step %0d: the callback on %s read %0d, expected %0d", step, names[n],
                   last(n), expected[n]);
        end
        if (calls(n) !== called[n])
          $fatal(1, "step %0d: the callback on %s was called %0d times, expected %0d", step,
                 names[n], calls(n), called[n]);
      end
    end
    $display("All checks passed");
  end
endmodule

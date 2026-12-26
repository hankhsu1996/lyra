// A constraint reads each variable that is not random at the value it holds
// when `randomize()` is called (LRM 18.3), under the modes in force then (LRM
// 18.8, 18.9), over the objects its handles name then (LRM 18.5.8). So where the
// program changes any of these between two calls, the second call answers for
// what they are by then, however alike the two are otherwise.
module Top;
  class Leaf;
    rand bit [7:0] v;
    bit [7:0] state;
  endclass

  // Values held by the object, an element of its array, and another object.
  class Holder;
    rand bit [7:0] x, y, z;
    rand bit [127:0] w;
    bit [7:0] value;
    bit [7:0] entries[4];
    bit [127:0] wide;
    Leaf leaf;
    constraint c {
      x == value;
      y == entries[2];
      if (leaf == null) z == 99;
      else z == leaf.state;
      w == wide;
    }
  endclass

  // What a held condition leaves out is no part of what is asked.
  class Choice;
    rand bit [7:0] x, y, z;
    bit take_x;
    Leaf leaf;
    constraint fixed { x == 1; y == 2; }
    constraint chosen { (take_x ? x : y) == z; }
    constraint guarded { (take_x && leaf.state == 7) -> z == 1; }
  endclass

  // Two handles, which name two objects or one.
  class Pair;
    rand Leaf a, b;
    constraint c { a.v + 8'd1 == b.v; }
  endclass

  class Modes;
    rand bit [7:0] x, y;
    constraint above { y == x + 8'd1; }
    constraint low { x == 10; }
  endclass

  class Arrays;
    rand bit [7:0] d[];
    rand bit [7:0] m[int];
    rand bit [7:0] x;
    bit [7:0] q[$];
    int count;
    constraint sized {
      d.size() == count;
      foreach (d[i]) d[i] == 8'(i + count);
    }
    constraint each { foreach (m[k]) m[k] == 8'(k + count); }
    constraint listed { x inside {q}; }
  endclass

  class Computed;
    rand bit [7:0] x, y;
    bit [7:0] offset;
    function bit [7:0] moved(bit [7:0] from);
      return from + offset;
    endfunction
    constraint c { x < 100; y == moved(x); }
  endclass

  class Weighed;
    rand bit [7:0] x, s;
    int first, second;
    constraint c { x dist {1 := first, 2 := second}; }
    constraint kept { soft s == 5; }
  endclass

  class Cyclic;
    randc bit [1:0] c;
    bit [1:0] skipped;
    constraint other { c != skipped; }
  endclass

  function automatic void held_values();
    automatic Holder h = new;
    automatic Leaf leaves[2];
    foreach (leaves[i]) leaves[i] = new;
    for (int n = 0; n < 24; n++) begin
      h.value = 8'(n / 2);
      h.entries[2] = 8'(n / 3);
      h.entries[1] = 8'(n);
      h.wide = 128'(n / 4) << 100;
      h.leaf = (n % 3 == 2) ? null : leaves[n % 3];
      leaves[0].state = 8'(n);
      leaves[1].state = 8'(100 + n);
      if (!h.randomize()) $fatal(1, "held values: call %0d failed", n);
      if (h.x !== h.value || h.y !== h.entries[2] || h.w !== h.wide)
        $fatal(1, "held values: call %0d gave %0d %0d %h", n, h.x, h.y, h.w);
      if (h.z !== ((h.leaf == null) ? 8'd99 : h.leaf.state))
        $fatal(1, "held values: call %0d gave z %0d", n, h.z);
    end
  endfunction

  function automatic void held_conditions();
    automatic Choice c = new;
    automatic Leaf leaf = new;
    leaf.state = 7;
    for (int n = 0; n < 12; n++) begin
      c.take_x = n % 3 == 0;
      c.leaf = c.take_x ? leaf : null;
      if (!c.randomize()) $fatal(1, "held conditions: call %0d failed", n);
      if (c.z !== (c.take_x ? 8'd1 : 8'd2))
        $fatal(1, "held conditions: call %0d gave z %0d", n, c.z);
    end
  endfunction

  function automatic void handles();
    automatic Pair p = new;
    automatic Leaf first = new;
    automatic Leaf second = new;
    automatic Leaf third = new;
    p.a = first;
    for (int n = 0; n < 12; n++) begin
      int answered;
      case (n % 3)
        0: p.b = second;
        1: p.b = first;
        2: p.b = third;
      endcase
      answered = p.randomize();
      // One object cannot hold a value one above its own.
      if (answered !== int'(n % 3 != 1))
        $fatal(1, "handles: call %0d answered %0d", n, answered);
      if (n % 3 != 1 && p.b.v !== 8'(p.a.v + 8'd1))
        $fatal(1, "handles: call %0d gave %0d %0d", n, p.a.v, p.b.v);
    end
  endfunction

  function automatic void modes();
    automatic Modes m = new;
    for (int n = 0; n < 16; n++) begin
      m.x.rand_mode(int'(n[0]));
      m.low.constraint_mode(int'(n[1]));
      if (!n[0]) m.x = 8'(n[1] ? 10 : 50 + n);
      if (!m.randomize()) $fatal(1, "modes: call %0d failed", n);
      if (m.y !== 8'(m.x + 8'd1))
        $fatal(1, "modes: call %0d gave %0d %0d", n, m.x, m.y);
      if (n[1] && m.x !== 10) $fatal(1, "modes: call %0d gave x %0d", n, m.x);
      if (!n[0] && !n[1] && m.x !== 8'(50 + n))
        $fatal(1, "modes: call %0d changed x to %0d", n, m.x);
    end
  endfunction

  function automatic void arrays();
    automatic Arrays a = new;
    for (int n = 0; n < 12; n++) begin
      a.count = (n * 5) % 7;
      a.m[n * 3] = 0;
      if (n > 4) a.m.delete((n - 5) * 3);
      a.q = '{};
      repeat (1 + n % 3) a.q.push_back(8'(n));
      if (!a.randomize()) $fatal(1, "arrays: call %0d failed", n);
      if (a.d.size() !== a.count)
        $fatal(1, "arrays: call %0d gave %0d elements", n, a.d.size());
      foreach (a.d[i])
        if (a.d[i] !== 8'(i + a.count))
          $fatal(1, "arrays: call %0d gave d[%0d] %0d", n, i, a.d[i]);
      foreach (a.m[k])
        if (a.m[k] !== 8'(k + a.count))
          $fatal(1, "arrays: call %0d gave m[%0d] %0d", n, k, a.m[k]);
      if (a.x !== 8'(n)) $fatal(1, "arrays: call %0d gave x %0d", n, a.x);
    end
  endfunction

  function automatic void what_the_call_says();
    automatic Modes m = new;
    for (int n = 0; n < 12; n++) begin
      automatic bit [7:0] wanted = 8'(n / 2);
      automatic bit [7:0] v;
      m.low.constraint_mode(0);
      if (n[0]) begin
        if (!m.randomize() with { x == wanted; })
          $fatal(1, "inline: call %0d failed", n);
        if (m.x !== wanted) $fatal(1, "inline: call %0d gave %0d", n, m.x);
      end else begin
        m.x = 8'(200 + n);
        if (!m.randomize(y)) $fatal(1, "listed: call %0d failed", n);
        if (m.x !== 8'(200 + n)) $fatal(1, "listed: call %0d gave %0d", n, m.x);
      end
      if (m.y !== 8'(m.x + 8'd1)) $fatal(1, "call %0d gave y %0d", n, m.y);
      if (!std::randomize(v) with { v == wanted + 8'd3; })
        $fatal(1, "scope: call %0d failed", n);
      if (v !== 8'(wanted + 8'd3)) $fatal(1, "scope: call %0d gave %0d", n, v);
    end
  endfunction

  function automatic void computed_values();
    automatic Computed c = new;
    for (int n = 0; n < 12; n++) begin
      c.offset = 8'(n / 2);
      if (!c.randomize()) $fatal(1, "computed: call %0d failed", n);
      if (c.y !== 8'(c.x + c.offset))
        $fatal(1, "computed: call %0d gave %0d %0d", n, c.x, c.y);
    end
  endfunction

  function automatic void weights_and_preferences();
    automatic Weighed w = new;
    for (int n = 0; n < 12; n++) begin
      w.first = int'(n % 2 == 0);
      w.second = int'(n % 2 == 1);
      if (n % 3 == 0) begin
        if (!w.randomize() with { s == 6; }) $fatal(1, "soft: call %0d", n);
      end else begin
        if (!w.randomize()) $fatal(1, "weights: call %0d failed", n);
      end
      if (w.x !== ((n % 2 == 0) ? 8'd1 : 8'd2))
        $fatal(1, "weights: call %0d gave %0d", n, w.x);
      if (w.s !== ((n % 3 == 0) ? 8'd6 : 8'd5))
        $fatal(1, "soft: call %0d gave %0d", n, w.s);
    end
  endfunction

  function automatic void cycles();
    automatic Cyclic c = new;
    for (int n = 0; n < 12; n++) begin
      // Three calls under each value left out, which give the other three.
      automatic bit [3:0] seen = '0;
      c.skipped = 2'(n);
      repeat (3) begin
        if (!c.randomize()) $fatal(1, "cycle: round %0d failed", n);
        if (seen[c.c]) $fatal(1, "cycle: round %0d gave %0d twice", n, c.c);
        seen[c.c] = 1;
      end
      if (seen[c.skipped]) $fatal(1, "cycle: round %0d gave the one left out", n);
    end
  endfunction

  initial begin
    held_values();
    held_conditions();
    handles();
    modes();
    arrays();
    what_the_call_says();
    computed_values();
    weights_and_preferences();
    cycles();
    $display("All checks passed");
  end
endmodule

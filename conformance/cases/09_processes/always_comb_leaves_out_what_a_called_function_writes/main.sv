// The implicit list of an always_comb leaves out any expression that is also
// written within the block or within any function called within the block
// (LRM 9.2.2.2.1 b), and always_latch follows the same rules (LRM 9.2.2.3). So
// a block that calls a function writing a variable by a nonblocking
// assignment, then reads that variable, does not run itself again when the
// write lands after the block has gone back to waiting. That holds however
// the clause reaches the function: one of the module, of a package, of a
// child instance or a generate block named by a hierarchical call, of an
// interface reached through a port, a static method named through its class
// wherever the class is declared, a function another function calls, one
// calling itself, and a function the default of an omitted argument calls,
// which is called within the block like any other (LRM 13.5.3). Each block
// writes a value it computes from a variable of the module, so a change of
// that variable runs it once, and a block that left the write out runs again
// when its own write lands.
package Lib;
  int level = 0;

  function automatic void put(int v);
    level <= v;
  endfunction
endpackage

class Holder;
  static int held = 0;

  static function void put(int v);
    held <= v;
  endfunction
endclass

interface Port;
  int kept = 0;

  function automatic void put(int v);
    kept <= v;
  endfunction
endinterface

module Child;
  int own = 0;

  function automatic void put(int v);
    own <= v;
  endfunction
endmodule

module Reader (Port p, input int poke);
  int runs = 0;
  int r = 0;
  always_comb begin
    runs++;
    p.put(poke + 1);
    r = p.kept;
  end
endmodule

module Top;
  int poke = 0;

  Child child ();
  Port port ();
  Reader reader (.p(port), .poke(poke));

  int local_v = 0;
  class Local;
    static function void put(int v);
      local_v <= v;
    endfunction
  endclass

  if (1) begin : gen
    int in_block = 0;

    function automatic void put(int v);
      in_block <= v;
    endfunction
  end

  int plain_v = 0;
  function automatic void put_plain(int v);
    plain_v <= v;
  endfunction

  int nested_v = 0;
  function automatic void put_nested_inner(int v);
    nested_v <= v;
  endfunction
  function automatic void put_nested(int v);
    put_nested_inner(v);
  endfunction

  int bottom_v = 0;
  function automatic void put_at_bottom(int n, int v);
    if (n <= 0) bottom_v <= v;
    else put_at_bottom(n - 1, v);
  endfunction

  int default_v = 0;
  function automatic int put_by_default();
    default_v <= poke + 1;
    return 0;
  endfunction
  function automatic void defaulted(int a = put_by_default());
  endfunction

  int latch_v = 0;
  function automatic void put_latch(int v);
    latch_v <= v;
  endfunction

  int runs_plain, runs_nested, runs_package, runs_class, runs_local;
  int runs_child, runs_gen, runs_bottom, runs_default, runs_latch;
  int before_plain, before_nested, before_package, before_class;
  int before_local, before_child, before_gen, before_bottom;
  int before_default, before_latch, before_port;
  int r_plain, r_nested, r_package, r_class, r_local, r_child, r_gen;
  int r_bottom, r_default, r_latch;

  always_comb begin
    runs_plain++;
    put_plain(poke + 1);
    r_plain = plain_v;
  end

  always_comb begin
    runs_nested++;
    put_nested(poke + 1);
    r_nested = nested_v;
  end

  always_comb begin
    runs_package++;
    Lib::put(poke + 1);
    r_package = Lib::level;
  end

  always_comb begin
    runs_class++;
    Holder::put(poke + 1);
    r_class = Holder::held;
  end

  always_comb begin
    runs_local++;
    Local::put(poke + 1);
    r_local = local_v;
  end

  always_comb begin
    runs_child++;
    child.put(poke + 1);
    r_child = child.own;
  end

  always_comb begin
    runs_gen++;
    gen.put(poke + 1);
    r_gen = gen.in_block;
  end

  always_comb begin
    runs_bottom++;
    put_at_bottom(3, poke + 1);
    r_bottom = bottom_v;
  end

  always_comb begin
    runs_default++;
    defaulted();
    r_default = default_v;
  end

  always_latch begin
    runs_latch++;
    put_latch(poke + 1);
    r_latch = latch_v;
  end

  initial begin
    #1;
    before_plain = runs_plain;
    before_nested = runs_nested;
    before_package = runs_package;
    before_class = runs_class;
    before_local = runs_local;
    before_child = runs_child;
    before_gen = runs_gen;
    before_bottom = runs_bottom;
    before_default = runs_default;
    before_latch = runs_latch;
    before_port = reader.runs;
    poke = 1;
    #1;
  end

  final begin
    if (runs_plain - before_plain !== 1)
      $fatal(1, "a function of the module ran the block %0d times, expected 1",
             runs_plain - before_plain);
    if (runs_nested - before_nested !== 1)
      $fatal(1, "a function a function calls ran the block %0d times, expected 1",
             runs_nested - before_nested);
    if (runs_package - before_package !== 1)
      $fatal(1, "a package function ran the block %0d times, expected 1",
             runs_package - before_package);
    if (runs_class - before_class !== 1)
      $fatal(1, "a static method ran the block %0d times, expected 1",
             runs_class - before_class);
    if (runs_local - before_local !== 1)
      $fatal(1, "a static method of a class the module declares ran the block %0d times, expected 1",
             runs_local - before_local);
    if (runs_child - before_child !== 1)
      $fatal(1, "a child's function ran the block %0d times, expected 1",
             runs_child - before_child);
    if (runs_gen - before_gen !== 1)
      $fatal(1, "a generate block's function ran the block %0d times, expected 1",
             runs_gen - before_gen);
    if (runs_bottom - before_bottom !== 1)
      $fatal(1, "a function calling itself ran the block %0d times, expected 1",
             runs_bottom - before_bottom);
    if (runs_default - before_default !== 1)
      $fatal(1, "a function a default calls ran the block %0d times, expected 1",
             runs_default - before_default);
    if (runs_latch - before_latch !== 1)
      $fatal(1, "an always_latch ran %0d times, expected 1",
             runs_latch - before_latch);
    if (reader.runs - before_port !== 1)
      $fatal(1, "a function through an interface port ran the block %0d times, expected 1",
             reader.runs - before_port);
    if (r_plain !== 1 || r_nested !== 1 || r_package !== 1 || r_class !== 1
        || r_local !== 1 || r_child !== 1 || r_gen !== 1 || r_bottom !== 1
        || r_default !== 1 || r_latch !== 1 || reader.r !== 1)
      $fatal(1, "a block read what its own write had not yet landed as %0d %0d %0d %0d %0d %0d %0d %0d %0d %0d %0d, expected 1 each",
             r_plain, r_nested, r_package, r_class, r_local, r_child, r_gen,
             r_bottom, r_default, r_latch, reader.r);
    $display("All checks passed");
  end
endmodule

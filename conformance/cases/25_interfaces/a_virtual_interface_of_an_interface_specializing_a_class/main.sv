// A virtual interface holds any instance of its interface (LRM 25.9), and an
// interface may specialize a package's generic class on types it declares
// itself, which makes each specialization a type of each of its instances (LRM
// 6.22, 8.25); a covergroup's coverpoints over those types do too (LRM 19.5).
// That holds wherever the instances stand, a bind placing them included (LRM
// 23.11), whatever they are named, and whether or not another module
// specializes a class on one instance's type through a port.
package lib;
  class Box #(type T = int);
    T item;
  endclass
endpackage

interface Port;
  typedef enum int { A0, A1 } wide_e;
  typedef enum logic [1:0] { B0, B1, B2 } narrow_e;

  lib::Box #(wide_e) bw = new;
  lib::Box #(narrow_e) bn = new;
  wide_e w;
  narrow_e n;

  covergroup cg;
    coverpoint w;
    coverpoint n;
  endgroup
  cg seen = new;

  function automatic int put(int value);
    bw.item = wide_e'(value % 2);
    bn.item = narrow_e'(value % 3);
    w = bw.item;
    n = bn.item;
    seen.sample();
    return int'(bw.item) + int'(bn.item);
  endfunction
endinterface

// Specializes a class on the type of the one Port it is bound to.
module User (Port p);
  typedef p.narrow_e local_e;
  lib::Box #(local_e) mine = new;

  initial mine.item = p.B2;
endmodule

module Probe;
  Port port ();
endmodule

module ProbeUsed;
  Port port ();
  User user (.p(port));
endmodule

class Handle;
  virtual Port v;
endclass

module M0;
endmodule
module M1;
endmodule
module M2;
endmodule
module M3;
endmodule
module M4;
endmodule
module M5;
endmodule

module Top;
  M0 a1 ();
  M1 b1 ();
  M2 d1 ();
  M3 h1 ();
  M4 k1 ();
  M5 c1 ();

  bind M0 Probe probe ();
  bind M1 Probe probe ();
  bind M2 Probe probe ();
  bind M3 Probe probe ();
  bind M4 Probe probe ();
  bind M5 ProbeUsed probe ();

  Handle h = new;
  int sum = 0;

  initial begin
    h.v = a1.probe.port;
    sum += h.v.put(1);
    h.v = b1.probe.port;
    sum += h.v.put(2);
    h.v = d1.probe.port;
    sum += h.v.put(3);
    h.v = h1.probe.port;
    sum += h.v.put(4);
    h.v = k1.probe.port;
    sum += h.v.put(5);
    h.v = c1.probe.port;
    sum += h.v.put(6);
    #1;
    // (1 + 1) + (0 + 2) + (1 + 0) + (0 + 1) + (1 + 2) + (0 + 0)
    if (sum !== 9) $fatal(1, "sum was %0d, expected 9", sum);
    if (c1.probe.user.mine.item !== 2)
      $fatal(1, "a class specialized through a port holds the bound type");
    if (b1.probe.port.seen.get_inst_coverage() <= 0.0)
      $fatal(1, "a covergroup over the interface's types samples");
    $display("All checks passed");
  end
endmodule

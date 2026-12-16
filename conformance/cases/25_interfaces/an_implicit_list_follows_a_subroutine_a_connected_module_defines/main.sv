// A subroutine an interface declares `extern` and a connected module defines
// (LRM 25.7) is called through the interface, and the call runs the module's
// definition on the module's instance. An always_comb calling it is a block
// calling a function the clause analyzes as a normal function (LRM
// 9.2.2.2.1): what the definition reads is in the block's implicit list, so a
// change to it runs the block again, and what the definition writes is left
// out, so the block's own nonblocking write landing after it has gone back to
// waiting does not. That holds whether the block calls the function by a
// hierarchical name or through a port, and whether the interface declares the
// subroutine `extern` or a modport exports it.
interface Bus;
  extern function int Peek();
  extern function void Put(int v);
  modport provider(export Peek, export Put, export function int Twice());
  modport consumer(import Peek, import function int Twice());
endinterface

module Provider (
    Bus.provider b
);
  int k = 3;
  int sink = 0;

  function int b.Peek();
    return k + sink;
  endfunction

  function void b.Put(int v);
    sink <= v;
  endfunction

  function int b.Twice();
    return 2 * k;
  endfunction
endmodule

module Consumer (
    Bus.consumer b
);
  int seen = 0;
  int twice = 0;
  int runs = 0;

  always_comb begin
    runs++;
    seen = b.Peek();
    twice = b.Twice();
  end
endmodule

module Top;
  Bus bus ();
  Provider p (bus.provider);
  Consumer c (bus.consumer);

  int x = 0;
  int seen = 0;
  int runs = 0;
  int before_runs = 0;
  int before_consumer = 0;

  always_comb begin
    runs++;
    bus.Put(x + 1);
    seen = bus.Peek();
  end

  initial begin
    #1;
    before_runs = runs;
    before_consumer = c.runs;
    x = 1;
    #1;
    p.k = 9;
    #1;
  end

  final begin
    if (seen !== 11) $fatal(1, "seen was %0d, expected 11", seen);
    if (c.seen !== 11) $fatal(1, "c.seen was %0d, expected 11", c.seen);
    if (c.twice !== 18) $fatal(1, "c.twice was %0d, expected 18", c.twice);
    if (runs - before_runs !== 2)
      $fatal(1, "the block calling by a hierarchical name ran %0d times, expected 2",
             runs - before_runs);
    if (c.runs - before_consumer !== 2)
      $fatal(1, "the block calling through a port ran %0d times, expected 2",
             c.runs - before_consumer);
    $display("All checks passed");
  end
endmodule

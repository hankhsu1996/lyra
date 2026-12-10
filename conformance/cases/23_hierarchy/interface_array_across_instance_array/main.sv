// An actual connected to an array of instances is either distributed among the
// elements or replicated to each of them (LRM 23.3.3.5), and an interface port
// takes both forms: an array of interfaces whose size matches the instance
// array binds element to element in declaration order, while a single interface
// instance binds to every element. Each element therefore holds its own handle,
// so what one element reaches says which instance the connection gave it.
//
// The actual may itself be an interface port array of the module holding the
// instance array, whole, as a slice or as one element, and that port array may
// have come down through further ports. Its slowest-varying dimensions are
// matched with the instance array's, left index to left index whichever way
// each range runs, and what is left over is the port each element takes, so a
// two-dimensional array of interfaces splits into its cells across a
// two-dimensional instance array and into its rows across a one-dimensional
// one.
interface Bus;
  logic [7:0] addr;
  int hits;
endinterface

module Writer (
    Bus w
);
  logic [7:0] seen = 8'h3c;

  initial #1 begin
    seen   = w.addr;
    w.hits = w.hits + 1;
  end
endmodule

module Reader (
    Bus r
);
  logic [7:0] seen = 8'h3c;

  initial #1 seen = r.addr;
endmodule

module Couple (
    Bus r[2]
);
  logic [7:0] seen[2] = '{8'h3c, 8'h3c};

  initial #1 begin
    seen[0] = r[0].addr;
    seen[1] = r[1].addr;
  end
endmodule

module Quad (
    Bus q[4]
);
  Reader whole[4] (q);
  Reader slice[2] (q[1:2]);
  Reader down[3:0] (q);
  Reader each[2] (q[3]);
endmodule

module Forward (
    Bus f[4]
);
  Quad inner (f);
endmodule

module Grid (
    Bus g[2][2]
);
  Reader tile[2][2] (g);
  Couple rows[2] (g);
  Reader row[2] (g[1]);
endmodule

module Top;
  Bus bank[2] ();
  Bus one ();
  Bus quad[4] ();
  Bus other[4] ();
  Bus grid[2][2] ();

  Writer split[2] (bank);
  Writer every[2] (one);
  Quad direct (other);
  Forward through (quad);
  Grid cells (grid);

  initial begin
    bank[0].addr = 8'ha5;
    bank[1].addr = 8'h5a;
    one.addr     = 8'hc3;
    quad[0].addr    = 8'h10;
    quad[1].addr    = 8'h11;
    quad[2].addr    = 8'h12;
    quad[3].addr    = 8'h13;
    other[0].addr   = 8'h20;
    other[1].addr   = 8'h21;
    other[2].addr   = 8'h22;
    other[3].addr   = 8'h23;
    grid[0][0].addr = 8'h30;
    grid[0][1].addr = 8'h31;
    grid[1][0].addr = 8'h32;
    grid[1][1].addr = 8'h33;
  end

  // Fails the run when an element did not read the interface instance the
  // connection gave it.
  function automatic void Expect(logic [7:0] got, logic [7:0] want, string what);
    if (got !== want) $fatal(1, "%s was %h, expected %h", what, got, want);
  endfunction

  final begin
    Expect(split[0].seen, 8'ha5, "split[0].seen");
    Expect(split[1].seen, 8'h5a, "split[1].seen");
    Expect(every[0].seen, 8'hc3, "every[0].seen");
    Expect(every[1].seen, 8'hc3, "every[1].seen");
    if (bank[0].hits !== 1) $fatal(1, "bank[0].hits was %0d, expected 1", bank[0].hits);
    if (bank[1].hits !== 1) $fatal(1, "bank[1].hits was %0d, expected 1", bank[1].hits);
    if (one.hits !== 2) $fatal(1, "one.hits was %0d, expected 2", one.hits);

    Expect(direct.whole[0].seen, 8'h20, "direct.whole[0].seen");
    Expect(direct.whole[1].seen, 8'h21, "direct.whole[1].seen");
    Expect(direct.whole[2].seen, 8'h22, "direct.whole[2].seen");
    Expect(direct.whole[3].seen, 8'h23, "direct.whole[3].seen");
    Expect(direct.slice[0].seen, 8'h21, "direct.slice[0].seen");
    Expect(direct.slice[1].seen, 8'h22, "direct.slice[1].seen");
    Expect(direct.down[3].seen, 8'h20, "direct.down[3].seen");
    Expect(direct.down[2].seen, 8'h21, "direct.down[2].seen");
    Expect(direct.down[1].seen, 8'h22, "direct.down[1].seen");
    Expect(direct.down[0].seen, 8'h23, "direct.down[0].seen");
    Expect(direct.each[0].seen, 8'h23, "direct.each[0].seen");
    Expect(direct.each[1].seen, 8'h23, "direct.each[1].seen");

    Expect(through.inner.whole[0].seen, 8'h10, "through.inner.whole[0].seen");
    Expect(through.inner.whole[3].seen, 8'h13, "through.inner.whole[3].seen");
    Expect(through.inner.slice[0].seen, 8'h11, "through.inner.slice[0].seen");
    Expect(through.inner.down[3].seen, 8'h10, "through.inner.down[3].seen");
    Expect(through.inner.down[0].seen, 8'h13, "through.inner.down[0].seen");
    Expect(through.inner.each[1].seen, 8'h13, "through.inner.each[1].seen");

    Expect(cells.tile[0][0].seen, 8'h30, "cells.tile[0][0].seen");
    Expect(cells.tile[0][1].seen, 8'h31, "cells.tile[0][1].seen");
    Expect(cells.tile[1][0].seen, 8'h32, "cells.tile[1][0].seen");
    Expect(cells.tile[1][1].seen, 8'h33, "cells.tile[1][1].seen");
    Expect(cells.rows[0].seen[0], 8'h30, "cells.rows[0].seen[0]");
    Expect(cells.rows[0].seen[1], 8'h31, "cells.rows[0].seen[1]");
    Expect(cells.rows[1].seen[0], 8'h32, "cells.rows[1].seen[0]");
    Expect(cells.rows[1].seen[1], 8'h33, "cells.rows[1].seen[1]");
    Expect(cells.row[0].seen, 8'h32, "cells.row[0].seen");
    Expect(cells.row[1].seen, 8'h33, "cells.row[1].seen");
    $display("All checks passed");
  end
endmodule

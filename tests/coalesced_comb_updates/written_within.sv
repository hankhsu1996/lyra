// What a design built with `--coalesce-comb-updates` answers where foreign code
// a combinational procedure calls writes a port of a reader that is left out of
// the changes that cannot matter to it, and then writes over the reader's
// output (LRM 38.34). The reader writes 0 there again exactly where the port
// changed. What the port was written to at the start, long before, says nothing
// of that.
module Reader (
    input var logic x,
    input logic en,
    output var logic y
);
  always_comb y = x & en;
endmodule

// The same port, passed on to the reader by another.
module Between (
    input var logic x,
    input logic en
);
  Reader r (.x(x), .en(en), .y());
endmodule

module Top;
  import "DPI-C" context function void put(input string name, input int value);

  logic en = 1'b0;
  logic go = 1'b0;

  // Bit 0 of a copy's number is what its ports show, bit 1 what is written.
  for (genvar i = 0; i < 4; i++) begin : g
    logic level = 1'b0;
    logic given, passed;
    Reader r (.x(given), .en(en), .y());
    Between b (.x(passed), .en(en));
    always_comb begin
      given = level;
      passed = level;
      if (go) begin
        put($sformatf("Top.g[%0d].r.x", i), i >> 1);
        put($sformatf("Top.g[%0d].r.y", i), 1);
        put($sformatf("Top.g[%0d].b.x", i), i >> 1);
        put($sformatf("Top.g[%0d].b.r.y", i), 1);
      end
    end
    initial begin
      #1;
      put($sformatf("Top.g[%0d].r.x", i), 1);
      put($sformatf("Top.g[%0d].b.x", i), 1);
      #1;
      // Enough changes that no reader waits on what makes them.
      repeat (40 + i % 2) #1 level = ~level;
    end
    final begin
      if (r.y !== (i == 0 || i == 3))
        $fatal(1, "copy %0d: the output is %b", i, r.y);
      if (b.r.y !== (i == 0 || i == 3))
        $fatal(1, "copy %0d: the output behind a port is %b", i, b.r.y);
      if (i == 3) $display("All checks passed");
    end
  end

  initial #50 go = 1'b1;
endmodule

// An event control waits for a change from what its expression is worth where
// the wait begins (LRM 9.4.2), and a procedure waits there only once it reaches
// the control again. So a procedure that writes what its own event control
// watches is not woken by that write, which it makes while it runs, and its next
// wait measures from the value it left rather than from the value that woke it.
// A continuous assignment is not such a procedure: it is sensitive whenever it
// executes, its own update included (LRM 4.9.1).
module Top;
  bit c;
  int rises;

  always @(posedge c) begin
    c = 0;
    rises++;
  end

  bit [1:0] v;
  int changes;

  always @(v) begin
    v = 2'b00;
    changes++;
  end

  bit [3:0] counted;
  bit [3:0] limit;

  assign counted = counted < limit ? counted + 1 : counted;

  initial begin
    #1 c = 1;
    #1 c = 1;
    #1 v = 2'b01;
    #1 v = 2'b10;
    #1 limit = 4'd9;
    #1;
    if (rises != 2) $fatal(1, "rises was %0d, expected 2", rises);
    if (c !== 1'b0) $fatal(1, "c was %b, expected 0", c);
    if (changes != 2) $fatal(1, "changes was %0d, expected 2", changes);
    if (v !== 2'b00) $fatal(1, "v was %b, expected 00", v);
    if (counted !== 4'd9) $fatal(1, "counted was %0d, expected 9", counted);
    $display("All checks passed");
  end
endmodule

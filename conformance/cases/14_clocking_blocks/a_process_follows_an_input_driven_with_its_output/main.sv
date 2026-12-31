// The drives of a clocking block land in the Re-NBA region (LRM 14.16.2), and
// what they change runs the design's processes once the reactive region set is
// empty (LRM 4.5). So where one event of the block lands a value on an input of
// a process and one on the process's output, the process runs after both and
// writes its output again, however many earlier changes of the input left the
// output as it was. Where the input was driven to the value it had, the
// process does not run and the output keeps what was driven.
module Top;
  logic clk = 1'b0;
  always #5 clk = !clk;

  logic x = 1'b0, en = 1'b0, y;
  always @(x or en) y = x & en;

  clocking cb @(posedge clk);
    output x, y;
  endclocking

  initial begin
    repeat (40) begin
      cb.x <= !x;
      @(cb);
      @(negedge clk);
    end

    cb.x <= !x;
    cb.y <= 1'b1;
    @(cb);
    @(negedge clk);
    if (y !== 1'b0) $fatal(1, "x and y driven: y was %b, expected 0", y);

    repeat (40) begin
      cb.x <= !x;
      @(cb);
      @(negedge clk);
    end

    cb.x <= x;
    cb.y <= 1'b1;
    @(cb);
    @(negedge clk);
    if (y !== 1'b1) $fatal(1, "x kept and y driven: y was %b, expected 1", y);
    $display("All checks passed");
    $finish;
  end
endmodule

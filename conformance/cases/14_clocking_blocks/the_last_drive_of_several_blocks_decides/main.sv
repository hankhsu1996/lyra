// "When the same variable is an output from multiple clocking blocks, the last
// drive determines the value of the variable" (LRM 14.16.2). Where two blocks
// share a clocking event and one procedure drives through both before it, the
// drives mature together, and the last is the one the procedure made last,
// since the statements of a begin-end block execute in the order they are
// written (LRM 4.6) -- whichever block it was made through, and whichever block
// is declared first.
module Top;
  logic clk = 0;
  logic [3:0] v = 0;

  clocking first @(posedge clk);
    output v;
  endclocking
  clocking second @(posedge clk);
    output v;
  endclocking

  task automatic edge_at();
    #1 clk = 1;
    #1 clk = 0;
  endtask

  initial begin
    edge_at();

    #1;
    first.v <= 1;
    second.v <= 2;
    edge_at();
    if (v !== 2) $fatal(1, "second's drive came last and v is %0d, expected 2", v);

    #1;
    second.v <= 3;
    first.v <= 4;
    edge_at();
    if (v !== 4) $fatal(1, "first's drive came last and v is %0d, expected 4", v);

    #1;
    first.v <= 5;
    second.v <= 6;
    first.v <= 7;
    edge_at();
    if (v !== 7) $fatal(1, "first drove again and v is %0d, expected 7", v);
    $display("All checks passed");
    $finish;
  end
endmodule

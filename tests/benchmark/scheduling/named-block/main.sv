// @measure: run
// @work: cycle
//
// Every clock edge runs many processes written as named blocks, and one that
// calls a function holding a named block once for each of them, so a cycle
// here is dominated by entering and leaving scopes a `disable` can name (LRM
// 9.6.2). Nothing disables any of them.
module Top;
  localparam int NUM_BLOCKS = 32;

  int num_cycles;
  logic clk;

  initial begin
    if (!$value$plusargs("work=%d", num_cycles)) num_cycles = 1000;
  end

  initial begin
    clk = 0;
    forever #5 clk = ~clk;
  end

  int count [0:NUM_BLOCKS-1];

  genvar gi;
  generate
    for (gi = 0; gi < NUM_BLOCKS; gi++) begin : counter
      always @(posedge clk) begin : outer
        begin : inner
          count[gi] = count[gi] + gi;
        end
      end
    end
  endgenerate

  function automatic int smaller(int a, int b);
    begin : pick
      if (a < b) return a;
      smaller = b;
    end
  endfunction

  int least;
  always @(posedge clk) begin
    least = NUM_BLOCKS;
    for (int i = 0; i < NUM_BLOCKS; i++) least = smaller(least, i);
  end

  int cycle_count;
  always @(posedge clk) begin
    cycle_count <= cycle_count + 1;
    if (cycle_count == num_cycles) begin
      $display("named-block done: least=%0d, cycles=%0d", least, cycle_count);
      $finish;
    end
  end
endmodule

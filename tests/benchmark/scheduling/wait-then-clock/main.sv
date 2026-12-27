// @measure: run
// @work: cycle
//
// A thousand processes each waiting for an enable and then for the clock, as a
// driver or a monitor does on every beat (LRM 9.4.3, 9.4.2). The enable is low
// at the edge and returns before the next one, so in a cycle the clock lets
// every process go, it finds the enable low and stops, and the enable returning
// lets it go to stop at the clock again: two wakes and two stops a process.
module Top;
  localparam int NUM_DRIVERS = 1024;

  int num_cycles;
  logic clk;
  logic enable;
  int beats [0:NUM_DRIVERS-1];

  genvar gi;
  generate
    for (gi = 0; gi < NUM_DRIVERS; gi++) begin : driver
      initial begin
        beats[gi] = 0;
        forever begin
          wait (enable === 1'b1);
          @(posedge clk);
          beats[gi]++;
        end
      end
    end
  endgenerate

  initial begin
    if (!$value$plusargs("work=%d", num_cycles)) num_cycles = 1000;
    clk = 0;
    enable = 1;
    repeat (num_cycles) begin
      #5 enable = 0;
      clk = 1;
      #5 clk = 0;
      enable = 1;
    end
    $display("wait-then-clock done: beats[0]=%0d, cycles=%0d", beats[0],
             num_cycles);
    $finish;
  end
endmodule

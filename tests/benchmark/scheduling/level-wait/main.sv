// @measure: run
// @work: cycle
//
// Sixty-four processes each waiting for a condition over its own flag and a
// shared enable, which one flag toggles per cycle. A process tests the
// condition, finds it false, and stops until something the test read changes,
// then tests it again (LRM 9.4.3): so a cycle here is one such process woken
// and stopped twice, the cost a design pays wherever a `wait` condition stands
// in a loop -- handshakes, testbench synchronization, a driver waiting for a
// grant.
module Top;
  localparam int NUM_WAITERS = 64;

  int num_cycles;
  logic clk;
  logic rst_n;

  initial begin
    if (!$value$plusargs("work=%d", num_cycles)) num_cycles = 1000;
  end

  initial begin
    clk = 0;
    forever #5 clk = ~clk;
  end

  initial begin
    rst_n = 0;
    #20 rst_n = 1;
  end

  logic [31:0] cycle_count;
  always_ff @(posedge clk or negedge rst_n) begin
    if (!rst_n)
      cycle_count <= 0;
    else
      cycle_count <= cycle_count + 1;
  end

  logic enable;
  logic [NUM_WAITERS-1:0] flags;
  always_ff @(posedge clk or negedge rst_n) begin
    if (!rst_n) begin
      enable <= 1;
      flags <= '0;
    end else begin
      flags[cycle_count[5:0]] <= ~flags[cycle_count[5:0]];
    end
  end

  int seen [0:NUM_WAITERS-1];

  genvar gi;
  generate
    for (gi = 0; gi < NUM_WAITERS; gi++) begin : waiter
      initial begin
        seen[gi] = 0;
        forever begin
          wait (enable && flags[gi]);
          seen[gi]++;
          wait (enable && !flags[gi]);
        end
      end
    end
  endgenerate

  always @(posedge clk) begin
    if (cycle_count == 32'(num_cycles)) begin
      $display("level-wait done: seen[0]=%0d, cycles=%0d", seen[0],
               cycle_count);
      $finish;
    end
  end
endmodule

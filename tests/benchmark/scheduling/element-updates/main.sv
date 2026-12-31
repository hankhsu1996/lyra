// @measure: run
// @work: cycle
//
// Every clock edge writes an element of a table in each of many processes, the
// thirteen fields of it together in one nonblocking assignment, so a cycle here
// is dominated by what a process pays to put one update off, keep it until it
// lands and store it whole.
module Top;
  localparam int ROWS = 8;
  localparam int COLUMNS = 8;

  typedef struct packed {
    logic valid;
    logic [3:0] kind;
    logic [31:0] address;
    logic [7:0] id;
    logic [1:0] state;
    logic [2:0] size;
    logic [15:0] mask;
    logic dirty;
    logic [4:0] way;
    logic [11:0] tag;
    logic [63:0] data;
    logic last;
    logic [6:0] count;
  } entry_t;

  int num_cycles;
  int cycle_count = 0;
  logic clk = 0;
  logic [63:0] seed = 64'h1;
  entry_t entries[ROWS][COLUMNS];

  initial begin
    if (!$value$plusargs("work=%d", num_cycles)) num_cycles = 1000;
    forever #5 clk = ~clk;
  end

  always_ff @(posedge clk) seed <= {seed[62:0], seed[63] ^ seed[3]};

  for (genvar row = 0; row < ROWS; row++) begin : rows
    for (genvar column = 0; column < COLUMNS; column++) begin : columns
      wire [63:0] next = seed + 64'(row * COLUMNS + column);
      always_ff @(posedge clk) begin
        entries[row][column] <= '{
          valid: next[0],
          kind: next[4:1],
          address: next[31:0],
          id: next[7:0],
          state: next[9:8],
          size: next[12:10],
          mask: next[15:0],
          dirty: next[5],
          way: next[20:16],
          tag: next[43:32],
          data: next,
          last: next[63],
          count: next[50:44]
        };
      end
    end
  end

  always_ff @(posedge clk) begin
    cycle_count <= cycle_count + 1;
    if (cycle_count == num_cycles) begin
      $display("element-updates done: %h, cycles=%0d", entries[3][4],
               cycle_count);
      $finish;
    end
  end
endmodule

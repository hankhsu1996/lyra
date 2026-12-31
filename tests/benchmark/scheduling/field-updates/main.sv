// @measure: run
// @work: cycle
//
// Every clock edge writes thirteen fields of an element of a table in each of
// many processes, each field a nonblocking assignment of its own, so a cycle
// here is dominated by what it costs to reach part of a variable and store
// into it, and to keep the thirteen updates until they land.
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
        entries[row][column].valid <= next[0];
        entries[row][column].kind <= next[4:1];
        entries[row][column].address <= next[31:0];
        entries[row][column].id <= next[7:0];
        entries[row][column].state <= next[9:8];
        entries[row][column].size <= next[12:10];
        entries[row][column].mask <= next[15:0];
        entries[row][column].dirty <= next[5];
        entries[row][column].way <= next[20:16];
        entries[row][column].tag <= next[43:32];
        entries[row][column].data <= next;
        entries[row][column].last <= next[63];
        entries[row][column].count <= next[50:44];
      end
    end
  end

  always_ff @(posedge clk) begin
    cycle_count <= cycle_count + 1;
    if (cycle_count == num_cycles) begin
      $display("field-updates done: %h, cycles=%0d", entries[3][4],
               cycle_count);
      $finish;
    end
  end
endmodule

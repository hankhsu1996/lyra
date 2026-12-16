// A posedge is a transition toward 1 and a negedge a transition toward 0,
// which by Table 9-2 makes 0 to x, 0 to z and x or z to 1 posedges and 1 to x,
// 1 to z and x or z to 0 negedges, and a move between x and z neither; `edge`
// is either of the two (LRM 9.4.2). On an expression wider than one bit the
// edge is detected only on the least significant bit of the expression, so a
// change confined to the other bits is no edge whatever it does to the value,
// and the same rule reads a bit-select, a part-select and an indexed
// part-select through the bits each of them names. An indexed part-select
// starting below the vector has its least significant bit outside it, which
// reads x and which no write moves (LRM 11.5.1), so no write to the bits it
// does hold is an edge of it -- whether the start is the same for every
// instance of the code or each generate block computes its own.
// The operand is any integral type (LRM 6.11.1), so an enumeration, a packed
// structure and a packed union are read for their least significant bit like
// any vector -- which is why a move to a numerically smaller enumerator can be
// a posedge and a move to a larger one no edge at all.
module Top;
  typedef enum bit [7:0] {EVEN_LOW = 8'h22, EVEN_HIGH = 8'h44, ODD = 8'h11} code_t;
  typedef struct packed {
    bit [3:0] upper;
    bit [3:0] lower;
  } pair_t;
  typedef union packed {
    bit [7:0] whole;
    pair_t split;
  } either_t;

  logic rising = 1'b0;
  logic falling = 1'b1;
  logic never_rises = 1'b1;
  logic both_ways = 1'b0;
  logic zero_to_x = 1'b0;
  logic x_to_one = 1'bx;
  logic one_to_x = 1'b1;
  logic x_to_zero = 1'bx;
  logic zero_to_z = 1'b0;
  logic z_to_one = 1'bz;
  logic one_to_z = 1'b1;
  logic z_to_zero = 1'bz;
  logic x_to_z = 1'bx;
  logic z_to_x = 1'bz;

  logic [7:0] whole = 8'h00;
  logic [7:0] noisy = 8'h00;
  logic [7:0] ranged = 8'h00;
  logic [7:0] ascending_part = 8'h00;
  logic [7:0] descending_part = 8'h00;
  localparam int Below = -2;
  logic [7:0] below = 8'h00;
  logic [7:0] stepped = 8'h00;

  code_t code = EVEN_LOW;
  pair_t pair = 8'h00;
  either_t either = 8'hFF;

  time rising_at;
  time falling_at;
  int never_rises_woke;
  time both_first_at;
  time both_second_at;
  time zero_to_x_at;
  time x_to_one_at;
  time one_to_x_at;
  time x_to_zero_at;
  time zero_to_z_at;
  time z_to_one_at;
  time one_to_z_at;
  time z_to_zero_at;
  int x_to_z_woke;
  int z_to_x_woke;
  time whole_at;
  time noisy_at;
  time ranged_at;
  time ascending_part_at;
  time descending_part_at;
  int below_woke;
  int stepped_woke[2];
  time code_at;
  time pair_at;
  time either_at;

  initial begin
    @(posedge rising);
    rising_at = $time;
  end

  initial begin
    @(negedge falling);
    falling_at = $time;
  end

  initial begin
    @(posedge never_rises);
    never_rises_woke = 1;
  end

  initial begin
    @(edge both_ways);
    both_first_at = $time;
    @(edge both_ways);
    both_second_at = $time;
  end

  initial begin
    @(posedge zero_to_x);
    zero_to_x_at = $time;
  end

  initial begin
    @(posedge x_to_one);
    x_to_one_at = $time;
  end

  initial begin
    @(negedge one_to_x);
    one_to_x_at = $time;
  end

  initial begin
    @(negedge x_to_zero);
    x_to_zero_at = $time;
  end

  initial begin
    @(posedge zero_to_z);
    zero_to_z_at = $time;
  end

  initial begin
    @(posedge z_to_one);
    z_to_one_at = $time;
  end

  initial begin
    @(negedge one_to_z);
    one_to_z_at = $time;
  end

  initial begin
    @(negedge z_to_zero);
    z_to_zero_at = $time;
  end

  initial begin
    @(edge x_to_z);
    x_to_z_woke = 1;
  end

  initial begin
    @(edge z_to_x);
    z_to_x_woke = 1;
  end

  initial begin
    @(posedge whole);
    whole_at = $time;
  end

  initial begin
    @(posedge noisy[3]);
    noisy_at = $time;
  end

  initial begin
    @(posedge ranged[7:4]);
    ranged_at = $time;
  end

  initial begin
    @(posedge ascending_part[3 +: 4]);
    ascending_part_at = $time;
  end

  initial begin
    @(posedge descending_part[6 -: 4]);
    descending_part_at = $time;
  end

  initial begin
    @(posedge below[Below +: 4]);
    below_woke = 1;
  end

  // The block for k = 0 starts below the vector; the one for k = 1 inside it.
  for (genvar k = 0; k < 2; k++) begin : stepping
    initial begin
      @(posedge stepped[k * 4 + Below +: 4]);
      stepped_woke[k] = 1;
    end
  end

  initial begin
    @(posedge code);
    code_at = $time;
  end

  initial begin
    @(posedge pair);
    pair_at = $time;
  end

  initial begin
    @(negedge either);
    either_at = $time;
  end

  initial begin
    #5;
    never_rises = 1'b0;
    whole = 8'hF0;
    noisy = 8'b0010_0000;
    ranged = 8'b1000_0000;
    ascending_part = 8'b0100_0000;
    descending_part = 8'b0100_0000;
    code = EVEN_HIGH;
    pair.upper = 4'hF;
    either.split.upper = 4'h0;
    #5;
    rising = 1'b1;
    falling = 1'b0;
    both_ways = 1'b1;
    zero_to_x = 1'bx;
    x_to_one = 1'b1;
    one_to_x = 1'bx;
    x_to_zero = 1'b0;
    zero_to_z = 1'bz;
    z_to_one = 1'b1;
    one_to_z = 1'bz;
    z_to_zero = 1'b0;
    x_to_z = 1'bz;
    z_to_x = 1'bx;
    whole = 8'hF1;
    noisy[3] = 1'b1;
    ranged[4] = 1'b1;
    ascending_part[3] = 1'b1;
    descending_part[3] = 1'b1;
    below[0] = 1'b1;
    stepped[0] = 1'b1;
    stepped[2] = 1'b1;
    code = ODD;
    pair.lower = 4'h1;
    either.whole = 8'h0E;
    #5;
    both_ways = 1'b0;
  end

  final begin
    if (rising_at !== 10)
      $fatal(1, "rising_at was %0d, expected 10", rising_at);
    if (falling_at !== 10)
      $fatal(1, "falling_at was %0d, expected 10", falling_at);
    if (never_rises_woke !== 0)
      $fatal(1, "never_rises_woke was %0d, expected 0", never_rises_woke);
    if (both_first_at !== 10)
      $fatal(1, "both_first_at was %0d, expected 10", both_first_at);
    if (both_second_at !== 15)
      $fatal(1, "both_second_at was %0d, expected 15", both_second_at);
    if (zero_to_x_at !== 10)
      $fatal(1, "zero_to_x_at was %0d, expected 10", zero_to_x_at);
    if (x_to_one_at !== 10)
      $fatal(1, "x_to_one_at was %0d, expected 10", x_to_one_at);
    if (one_to_x_at !== 10)
      $fatal(1, "one_to_x_at was %0d, expected 10", one_to_x_at);
    if (x_to_zero_at !== 10)
      $fatal(1, "x_to_zero_at was %0d, expected 10", x_to_zero_at);
    if (zero_to_z_at !== 10)
      $fatal(1, "zero_to_z_at was %0d, expected 10", zero_to_z_at);
    if (z_to_one_at !== 10)
      $fatal(1, "z_to_one_at was %0d, expected 10", z_to_one_at);
    if (one_to_z_at !== 10)
      $fatal(1, "one_to_z_at was %0d, expected 10", one_to_z_at);
    if (z_to_zero_at !== 10)
      $fatal(1, "z_to_zero_at was %0d, expected 10", z_to_zero_at);
    if (x_to_z_woke !== 0)
      $fatal(1, "x_to_z_woke was %0d, expected 0", x_to_z_woke);
    if (z_to_x_woke !== 0)
      $fatal(1, "z_to_x_woke was %0d, expected 0", z_to_x_woke);
    if (whole_at !== 10)
      $fatal(1, "whole_at was %0d, expected 10", whole_at);
    if (noisy_at !== 10)
      $fatal(1, "noisy_at was %0d, expected 10", noisy_at);
    if (ranged_at !== 10)
      $fatal(1, "ranged_at was %0d, expected 10", ranged_at);
    if (ascending_part_at !== 10)
      $fatal(1, "ascending_part_at was %0d, expected 10", ascending_part_at);
    if (descending_part_at !== 10)
      $fatal(1, "descending_part_at was %0d, expected 10",
             descending_part_at);
    if (below_woke !== 0)
      $fatal(1, "a select starting below the vector woke on a bit it holds");
    if (stepped_woke[0] !== 0)
      $fatal(1, "block 0, starting below the vector, woke on a bit it holds");
    if (stepped_woke[1] !== 1)
      $fatal(1, "block 1 did not wake on its least significant bit");
    if (code_at !== 10) $fatal(1, "code_at was %0d, expected 10", code_at);
    if (pair_at !== 10) $fatal(1, "pair_at was %0d, expected 10", pair_at);
    if (either_at !== 10)
      $fatal(1, "either_at was %0d, expected 10", either_at);
    $display("All checks passed");
  end
endmodule

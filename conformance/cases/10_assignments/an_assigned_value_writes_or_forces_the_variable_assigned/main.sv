// The value a blocking assignment gives is worked out before the assignment
// writes its target (LRM 10.4.1), so a function called for that value may
// itself write another part of the target's variable, or begin a force of it.
// Each part then holds what was last written to it and is an event for its own
// waits alone (LRM 9.4.2), and an assignment to a variable a force overrides
// leaves what it shows as the force has it (LRM 10.6.2).
module Top;
  typedef struct {
    logic [7:0] a;
    logic [7:0] b;
  } pair_t;

  pair_t pair = '{8'h00, 8'h00};
  int a_changes = 0, b_changes = 0;
  always @(pair.a) a_changes++;
  always @(pair.b) b_changes++;

  logic [7:0] forced = 8'h01;
  int forced_changes = 0;
  always @(forced) forced_changes++;

  function automatic logic [7:0] write_b();
    pair.b = pair.b + 8'h01;
    return 8'h42;
  endfunction

  function automatic logic [7:0] begin_force();
    force forced = 8'h77;
    return 8'h12;
  endfunction

  initial begin
    #1 a_changes = 0;
    b_changes = 0;
    pair.a = write_b();
    #1;
    if (pair.a !== 8'h42 || pair.b !== 8'h01)
      $fatal(1, "the pair was %h and %h, expected 42 and 01", pair.a, pair.b);
    if (a_changes !== 1 || b_changes !== 1)
      $fatal(1, "its members changed %0d and %0d times, expected 1 and 1",
             a_changes, b_changes);

    pair.a[3:0] += write_b();
    #1;
    if (pair.a !== 8'h44 || pair.b !== 8'h02)
      $fatal(1, "the pair was %h and %h, expected 44 and 02", pair.a, pair.b);
    if (a_changes !== 2 || b_changes !== 2)
      $fatal(1, "its members changed %0d and %0d times, expected 2 and 2",
             a_changes, b_changes);

    forced_changes = 0;
    forced[3:0] = begin_force();
    #1;
    if (forced !== 8'h77) $fatal(1, "forced was %h, expected 77", forced);
    if (forced_changes !== 1)
      $fatal(1, "forced changed %0d times, expected 1", forced_changes);
    release forced;
    forced[7:4] = 4'h3;
    #1;
    if (forced !== 8'h37)
      $fatal(1, "forced was %h once released, expected 37", forced);
    $display("All checks passed");
  end
endmodule

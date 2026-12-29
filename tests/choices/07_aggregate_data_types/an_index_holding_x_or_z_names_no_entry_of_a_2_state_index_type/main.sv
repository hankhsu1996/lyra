// @reports: warning line=51
// @reports: warning line=53
// @reports: warning line=55
// @reports: warning line=55
// @reports: warning line=57
// @reports: warning line=59
// @reports: warning line=67
// @reports: warning line=69
// @reports: warning line=71
// @reports: warning line=73
// @reports: warning line=81
//
// An index is "evaluated in terms of a cast to the index type", which for a
// 2-state index type makes an x a 0, and "a 4-state index expression containing
// x or z is invalid" (LRM 7.8.4). Lyra judges the expression as written, before
// the cast: a read gives the element's default, a write and a delete change
// nothing, exists answers 0, and a ref argument reaches storage no entry holds.
// Bits a wider index has past the index type are dropped by the cast and not
// looked at, and a cast the source writes is a 2-state expression, whose x is a
// 0 before it is an index.
module Top;
  typedef struct packed {
    bit [3:0] high;
    bit [3:0] low;
  } pair_t;

  int by_int[int];
  int by_pair[pair_t];
  int by_long[bit [99:0]];
  int nested[int][int];
  logic [31:0] unknown = 'x;
  logic [7:0] narrow = 8'b0000_000z;
  logic [63:0] past_the_index = {32'hx, 32'd0};
  int got = 77;

  task automatic set(ref int target);
    target = 9;
  endtask

  task automatic expect_untouched(string after);
    if (by_int.num() != 1 || by_int[0] != 5)
      $fatal(1, "after %s the array holds %p", after, by_int);
  endtask

  initial begin
    by_int[0] = 5;
    by_pair[0] = 5;
    by_long[0] = 5;
    nested[0][0] = 5;

    got = by_int[unknown];
    if (got != 0) $fatal(1, "a read at x gave %0d", got);
    by_int[unknown] = 7;
    expect_untouched("a write at x");
    by_int[unknown]++;
    expect_untouched("an increment at x");
    set(by_int[unknown]);
    expect_untouched("a ref argument at x");
    by_int[narrow + narrow] = 7;
    expect_untouched("a write at a sum holding x");
    if (by_int.exists(unknown) != 0) $fatal(1, "x exists");
    if (by_int.exists('z) != 0) $fatal(1, "z exists");
    by_int.delete(unknown);
    by_int.delete(narrow);
    expect_untouched("a delete at x");

    got = by_pair[narrow];
    if (got != 0) $fatal(1, "a read at z by a structure gave %0d", got);
    by_long[unknown] = 7;
    if (by_long.num() != 1 || by_long[0] != 5) $fatal(1, "wide: %p", by_long);
    nested[unknown][0] = 7;
    if (nested.num() != 1 || nested[0][0] != 5) $fatal(1, "outer: %p", nested);
    nested[0][unknown] = 7;
    if (nested[0].num() != 1 || nested[0][0] != 5)
      $fatal(1, "inner: %p", nested);

    if (by_int[past_the_index] != 5) $fatal(1, "a dropped x was looked at");
    if (by_int[int'(unknown)] != 5) $fatal(1, "a written cast kept its x");
    if (by_int.exists(int'(unknown)) != 1) $fatal(1, "cast: not found");

    by_int = '{32'hx: 7};
    if (by_int.num() != 0) $fatal(1, "a pattern's key of x: %p", by_int);
    $display("All checks passed");
  end
endmodule

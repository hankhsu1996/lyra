// An imported function is called wherever a native one is, in an expression, in
// another call's argument, as a statement, or, where it returns nothing, as a
// step of a `for` loop, and takes its arguments by position, by name, or by
// default (LRM 35.6, 12.7.1, 13.4.1, 13.5.3, 13.5.4). One not declared `pure`
// may read or write data outside its arguments, so each call written runs, a
// call whose result is discarded included (LRM 35.5.1.3, 35.5.2), while a
// continuous assignment and an `always_comb` procedure call theirs again when
// an operand changes (LRM 10.3.2, 9.2.2.2). A formal may go unnamed (LRM
// 35.5.4), and a pure function may have no arguments.
module Sub;
  import "DPI-C" pure function int digits(int a, int b, int c = 3);
endmodule

module Top;
  int base = 2;

  import "DPI-C" pure function int digits(int a, int b, int c = 3);
  import "DPI-C" pure digits = function int digits_by_two_defaults(
      int x, int y = 2, int z = base + 1);
  import "DPI-C" pure function int answer();
  import "DPI-C" function int count_up(int tag);
  import "DPI-C" function void count_quietly(int tag);
  import "DPI-C" function int count_so_far();
  import "DPI-C" function void store(int v);
  import "DPI-C" function int load();
  import "DPI-C" function int difference(int, int);
  import "DPI-C" function real twice(real);
  import "DPI-C" function int low_half(bit [15:0]);
  import "DPI-C" function int total(byte, shortint, longint);

  int noted;
  int rounds;
  import "DPI-C" function void advance(inout int i);
  import "DPI-C" advance = function void advance_by_default(
      inout int i = noted);
  import "DPI-C" context function void note_twice();
  export "DPI-C" function note;
  function void note();
    noted++;
  endfunction

  Sub sub ();

  int operand = 1;
  int driven;
  int combinational;

  assign driven = digits(operand, 0, 0);
  always_comb combinational = digits(0, operand, 0) + 1;

  function automatic void check(string what, int got, int want);
    if (got !== want) $fatal(1, "%s was %0d, expected %0d", what, got, want);
  endfunction

  initial begin
    check("all three given", digits(1, 2, 4), 124);
    check("the last omitted", digits(4, 5), 453);
    check("the middle omitted", digits_by_two_defaults(7, , 8), 728);
    check("a default from a variable", digits_by_two_defaults(1), 123);
    base = 5;
    check("that default read again", digits_by_two_defaults(1), 126);
    check("given by name", digits(.c(1), .a(2), .b(3)), 231);
    check("two operands", digits(1, 1, 1) + digits(0, 0, 1) * 2, 113);
    check("an argument of a call",
          digits(0, digits(0, 0, 4), digits(0, 0, 5)), 45);
    check("called through a hierarchical name", sub.digits(9, 8), 983);
    check("no arguments", answer(), 42);

    check("calls before any", count_so_far(), 0);
    void'(count_up(1));
    void'(count_up(1));
    void'(count_up(1));
    check("calls after three discarded", count_so_far(), 3);
    for (int i = 0; i < 10; i++) count_quietly(1);
    check("calls after ten in a loop", count_so_far(), 13);
    // 14 and 15, whichever operand is evaluated first.
    check("two calls alike", count_up(1) + count_up(1), 29);
    check("calls after those two", count_so_far(), 15);

    rounds = 0;
    for (int i = 0; i < 6; advance(i)) rounds++;
    check("rounds of a loop its step's inout ends", rounds, 3);
    rounds = 0;
    for (noted = 0; noted < 8; note_twice(), advance(noted)) rounds++;
    check("rounds of a loop with two steps", rounds, 2);
    rounds = 0;
    for (noted = 0; noted < 8; advance_by_default()) rounds++;
    check("rounds of a loop its step's default ends", rounds, 4);
    store(5);
    check("the first value stored", load(), 5);
    store(6);
    check("the second value stored", load(), 6);

    check("unnamed ints", difference(9, 4), 5);
    if (twice(1.25) != 2.5) $fatal(1, "an unnamed real gave %f", twice(1.25));
    check("an unnamed vector", low_half(16'hBEEF), 48879);
    check("three unnamed formals", total(-1, -20, -300), -321);

    #1;
    check("the continuous assignment", driven, 100);
    check("the combinational procedure", combinational, 11);
    operand = 2;
    #1;
    check("the continuous assignment again", driven, 200);
    check("the combinational procedure again", combinational, 21);
    $display("All checks passed");
  end
endmodule

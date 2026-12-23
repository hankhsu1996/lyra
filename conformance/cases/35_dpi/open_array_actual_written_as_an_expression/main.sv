// The unpacked dimensions of an open array formal follow the rules that govern
// a dynamic array formal (LRM 7.7), so an expression that may be passed to an
// `input` dynamic array may be passed to an `input` open one. An assignment
// pattern, an unpacked array concatenation, a string literal and a streaming
// concatenation take their type from what they are assigned to (LRM 10.9,
// 10.10, 5.9, 11.4.14), and here have as many elements as the source writes. An
// unpacked array concatenation takes in the elements of an array it names, and
// one written `{}` has none (LRM 10.10). Each dimension of a nested pattern is
// written by its own level, whichever of them the formal sizes. What a function
// or an array method returns is an array with a type of its own.
module Top;
  typedef struct {
    int x;
    int y;
  } point_t;

  import "DPI-C" function int digits_of(input int a[]);
  import "DPI-C" function int letters_of(input byte a[]);
  import "DPI-C" function int rows_of(input int a[][]);
  import "DPI-C" function int two_rows_of(input int a[1:2][]);
  import "DPI-C" function int pairs_of(input int a[][2]);
  import "DPI-C" function int points_of(input point_t p[]);

  int grown[];
  int fixed[3:1];
  int one;
  bit chosen;
  int evaluations;

  function automatic int counted(int value);
    evaluations++;
    return value;
  endfunction

  typedef int ints_t[];
  function automatic ints_t three_from(int first);
    return '{first, first + 1, first + 2};
  endfunction

  // The foreign side answers the elements as decimal digits below the number of
  // elements, so a size, an order and a value each change the answer.
  task automatic expect_digits(string what, int answer, int expected);
    if (answer !== expected)
      $fatal(1, "%s crossed as %0d, expected %0d", what, answer, expected);
  endtask

  initial begin
    grown = '{4, 5};
    fixed = '{1, 2, 3};
    one = 1;

    expect_digits("a pattern", digits_of('{1, 2, 3}), 3123);
    expect_digits("a pattern of one", digits_of('{one}), 11);
    expect_digits("a replicated pattern", digits_of('{3{one + 1}}), 3222);
    expect_digits("an indexed pattern", digits_of('{1: 6, 0: 7}), 276);
    expect_digits("a pattern in parentheses", digits_of(('{1, 2})), 212);

    chosen = 1;
    expect_digits("the first of two patterns",
                  digits_of(chosen ? '{1, 2} : '{3, 4, 5}), 212);
    chosen = 0;
    expect_digits("the second of two patterns",
                  digits_of(chosen ? '{1, 2} : '{3, 4, 5}), 3345);
    expect_digits("a pattern beside an array",
                  digits_of(chosen ? grown : '{3, 4, 5}), 3345);
    chosen = 1;
    expect_digits("an array beside a pattern",
                  digits_of(chosen ? grown : '{3, 4, 5}), 245);

    expect_digits("a concatenation", digits_of({one, 2, 3}), 3123);
    expect_digits("a concatenation of arrays", digits_of({grown, 9, fixed}),
                  6459123);
    expect_digits("an empty concatenation", digits_of({}), 0);
    expect_digits("a streaming concatenation", digits_of({<<int{fixed}}),
                  3321);
    expect_digits("a string literal", letters_of("abc"), 3123);

    expect_digits("a nested pattern", rows_of('{'{1, 2, 3}, '{4, 5, 6}}),
                  23123456);
    expect_digits("a pattern of arrays", rows_of('{grown, grown}), 224545);
    expect_digits("a pattern under a dimension the formal sizes",
                  two_rows_of('{'{1, 2, 3}, '{4, 5, 6}}), 23123456);
    expect_digits("a pattern over a dimension the formal sizes",
                  pairs_of('{'{1, 2}, '{3, 4}, '{5, 6}}), 32123456);
    expect_digits("a pattern of structures",
                  points_of('{'{x: 1, y: 2}, '{x: 3, y: 4}}), 21234);

    expect_digits("the array a function returns", digits_of(three_from(7)),
                  3789);
    expect_digits("the queue an array method returns",
                  digits_of(fixed.find with (item > 2)), 13);

    // Each element is evaluated once.
    expect_digits("a pattern of calls",
                  digits_of('{counted(7), counted(8)}), 278);
    if (evaluations !== 2)
      $fatal(1, "two elements were evaluated %0d times", evaluations);
    $display("All checks passed");
  end
endmodule

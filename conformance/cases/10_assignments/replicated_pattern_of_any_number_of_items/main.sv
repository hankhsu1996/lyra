// An assignment pattern that replicates its items lays the whole list down
// again as often as it is told to, and the standard sets no limit on how many
// items the list has, so a list of sixty-four is repeated as one of two is,
// whatever the items' type: a string, a structure holding one, a vector of any
// width, an integer (LRM 10.9.1). The value is the same in a variable's
// assignment, an argument and a return.

// Calls whose arguments share a prefix: 64 of them, `<p>000` through `<p>333`.
`define N4(f, p) f(p``0), f(p``1), f(p``2), f(p``3)
`define N16(f, p) `N4(f, p``0), `N4(f, p``1), `N4(f, p``2), `N4(f, p``3)
`define N64(f, p) `N16(f, p``0), `N16(f, p``1), `N16(f, p``2), `N16(f, p``3)

module Top;
  typedef struct {
    string name;
    int number;
  } named_t;

  typedef string texts_t [128];
  typedef named_t records_t [128];
  typedef logic [9999:0] wides_t [4];
  typedef int numbers_t [192];

  function automatic string text_of(int n);
    return $sformatf("a text whose last four characters are %0d", n);
  endfunction

  function automatic named_t named(int n);
    named.name = text_of(n);
    named.number = n;
  endfunction

  function automatic logic [9999:0] wide_of(int n);
    logic [9999:0] w = '0;
    w[9990:9975] = n[15:0];
    return w;
  endfunction

  function automatic int itself(int n);
    return n;
  endfunction

  function automatic texts_t returned();
    return '{2{`N64(text_of, 2)}};
  endfunction

  function automatic string last_of(texts_t t);
    return t[127];
  endfunction

  // The number the item at `i` writes: its position in base four, after `p`.
  function automatic int number(int p, int i);
    return 1000 * p + 100 * (i / 16 % 4) + 10 * (i / 4 % 4) + i % 4;
  endfunction

  function automatic bit writes(string text, int n);
    return text == {"a text whose last four characters are ",
                    $sformatf("%0d", n)};
  endfunction

  texts_t texts;
  texts_t from_return;
  records_t records;
  wides_t wides;
  numbers_t numbers;
  string as_argument;
  string variable = "kept";
  string pairs [4];

  initial begin
    texts = '{2{`N64(text_of, 1)}};
    from_return = returned();
    as_argument = last_of('{2{`N64(text_of, 3)}});
    records = '{2{`N64(named, 4)}};
    wides = '{2{wide_of(5), wide_of(6)}};
    numbers = '{3{`N64(itself, 7)}};
    pairs = '{2{text_of(8000), variable}};
  end

  final begin
    foreach (texts[i])
      if (!writes(texts[i], number(1, i % 64)))
        $fatal(1, "texts[%0d] was %s, expected %0d last", i, texts[i],
               number(1, i % 64));
    foreach (from_return[i])
      if (!writes(from_return[i], number(2, i % 64)))
        $fatal(1, "from_return[%0d] was %s, expected %0d last", i,
               from_return[i], number(2, i % 64));
    if (!writes(as_argument, 3333))
      $fatal(1, "as_argument was %s, expected 3333 last", as_argument);
    foreach (records[i])
      if (!writes(records[i].name, number(4, i % 64)) ||
          records[i].number !== number(4, i % 64))
        $fatal(1, "records[%0d] was %s and %0d, expected %0d", i,
               records[i].name, records[i].number, number(4, i % 64));
    foreach (wides[i])
      if (wides[i][9990:9975] !== (i % 2 == 0 ? 16'd5 : 16'd6))
        $fatal(1, "wides[%0d] held %0d, expected %0d", i, wides[i][9990:9975],
               5 + i % 2);
    foreach (numbers[i])
      if (numbers[i] !== number(7, i % 64))
        $fatal(1, "numbers[%0d] was %0d, expected %0d", i, numbers[i],
               number(7, i % 64));
    foreach (pairs[i])
      if (i % 2 == 0 ? !writes(pairs[i], 8000) : pairs[i] != "kept")
        $fatal(1, "pairs[%0d] was %s", i, pairs[i]);
    $display("All checks passed");
  end
endmodule

// A concatenation with an operand of string type is the text of every operand
// end to end, resized to hold all of it, and the standard sets no limit on how
// many it joins, so one of two hundred operands joins them as one of two does.
// The operands are strings functions return, variables and literals, and the
// value is the same wherever the concatenation stands (LRM 11.4.12.2). An
// operand whose evaluation disables the block the assignment is in ends the
// assignment there, so the target keeps what it held (LRM 9.6.2). An operand
// whose evaluation writes a variable another operand names may do so before or
// after that one is read, so the text there is what the variable held or what
// it was given, and nothing else (LRM 11.4.2).

// Names sharing a prefix: 64 of them, `<p>000` through `<p>333`.
`define N4(f, p) f(p``0), f(p``1), f(p``2), f(p``3)
`define N16(f, p) `N4(f, p``0), `N4(f, p``1), `N4(f, p``2), `N4(f, p``3)
`define N64(f, p) `N16(f, p``0), `N16(f, p``1), `N16(f, p``2), `N16(f, p``3)
`define X4(a) a, a, a, a
`define X64(a) `X4(`X4(`X4(a)))

module Top;
  localparam int kText = 42;
  string kept = "kept!";
  string rewritten;

  // `kText` characters, the last four of them the number.
  function automatic string text_of(int n);
    return $sformatf("a text whose last four characters are %0d", n);
  endfunction

  function automatic string leave(int n);
    if (n > 0) disable run.outer;
    return "never";
  endfunction

  function automatic string rewriting(string text);
    rewritten = text;
    return "|";
  endfunction

  function automatic string sixty_four();
    return {`N64(text_of, 1)};
  endfunction

  function automatic string into_a_local();
    automatic string joined = {`N16(text_of, 10), `N16(text_of, 11), kept};
    return joined;
  endfunction

  function automatic string sixty_four_variables();
    return {`X64(kept)};
  endfunction

  function automatic int length_of(string s);
    return s.len();
  endfunction

  // The number the operand at `i` of the 192 writes: its position in base
  // four, after which of the three groups it is in.
  function automatic int number(int i);
    return 1000 * (i / 64 + 1) + 100 * (i / 16 % 4) + 10 * (i / 4 % 4) + i % 4;
  endfunction

  string calls;
  string of_a_return;
  string of_a_local;
  string variables;
  string mixed;
  string unchanged;
  string by_a_branch;
  string beside_a_write;
  int as_argument;
  int after;

  initial begin : run
    calls = {`N64(text_of, 1), `N64(text_of, 2), `N64(text_of, 3)};
    variables = sixty_four_variables();
    of_a_return = sixty_four();
    of_a_local = into_a_local();
    mixed = {"<", `N64(text_of, 1), kept, `N64(text_of, 2), ">"};
    as_argument = length_of({`N64(text_of, 1), kept});

    unchanged = "unchanged";
    after = 0;
    begin : outer
      unchanged = {`N64(text_of, 1), leave(1), `N64(text_of, 2)};
      after = 1;
    end

    fork
      by_a_branch = {`N64(text_of, 1), kept};
    join

    rewritten = text_of(1000);
    beside_a_write = {rewritten, rewriting({`N4(text_of, 200)})};
  end

  // The first of the `count` operands `joined` opens with that is not there as
  // `text_of` wrote it, or -1.
  function automatic int first_wrong(string joined, int count);
    for (int i = 0; i < count; i++)
      if (joined.substr(i * kText, (i + 1) * kText - 1) != text_of(number(i)))
        return i;
    return -1;
  endfunction

  final begin
    if (calls.len() !== 192 * kText || first_wrong(calls, 192) !== -1)
      $fatal(1, "calls held %0d characters, wrong at operand %0d",
             calls.len(), first_wrong(calls, 192));
    if (of_a_return.len() !== 64 * kText || first_wrong(of_a_return, 64) !== -1)
      $fatal(1, "of_a_return held %0d characters, wrong at operand %0d",
             of_a_return.len(), first_wrong(of_a_return, 64));
    if (of_a_local.len() !== 32 * kText + 5 ||
        first_wrong(of_a_local, 32) !== -1 ||
        of_a_local.substr(32 * kText, 32 * kText + 4) != "kept!")
      $fatal(1, "of_a_local held %0d characters, wrong at operand %0d",
             of_a_local.len(), first_wrong(of_a_local, 32));
    if (variables != {64{"kept!"}})
      $fatal(1, "variables was %s, expected \"kept!\" 64 times", variables);
    if (mixed.len() !== 128 * kText + 7)
      $fatal(1, "mixed held %0d characters, expected %0d", mixed.len(),
             128 * kText + 7);
    if (mixed.substr(64 * kText - 3, 64 * kText + 5) != "1333kept!")
      $fatal(1, "the middle of mixed was \"%s\", expected \"1333kept!\"",
             mixed.substr(64 * kText - 3, 64 * kText + 5));
    if (mixed.substr(mixed.len() - 5, mixed.len() - 1) != "2333>")
      $fatal(1, "mixed ended \"%s\", expected \"2333>\"",
             mixed.substr(mixed.len() - 5, mixed.len() - 1));
    if (as_argument !== 64 * kText + 5)
      $fatal(1, "as_argument was %0d, expected %0d", as_argument,
             64 * kText + 5);
    if (unchanged != "unchanged" || after !== 0)
      $fatal(1, "unchanged was %s and after %0d, expected unchanged and 0",
             unchanged, after);
    if (by_a_branch.substr(64 * kText - 4, 64 * kText + 4) != "1333kept!")
      $fatal(1, "by_a_branch ended \"%s\", expected \"1333kept!\"",
             by_a_branch.substr(64 * kText - 4, 64 * kText + 4));
    if (beside_a_write != {text_of(1000), "|"} &&
        beside_a_write != {`N4(text_of, 200), "|"})
      $fatal(1, "beside_a_write was %s, expected the text before or after",
             beside_a_write);
    $display("All checks passed");
  end
endmodule

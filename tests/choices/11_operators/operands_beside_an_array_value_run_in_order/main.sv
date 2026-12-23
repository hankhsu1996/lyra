// The expressions of an argument list are evaluated in an order the standard
// calls undefined (LRM 13.5), and so are the operands of an operator (LRM
// 11.3.5). Lyra runs them first to last, as written. This case pins that choice
// where an operand is an array or a structure built for the place it goes to: a
// queue given the bound of the argument, the cast type or the member it becomes
// (LRM 7.10.5), an array taking the elements of one of another kind (LRM 7.6),
// and a list, a repeated list, a list with a default and a concatenation (LRM
// 10.9, 10.10), whose items run in order after the operand in front of them and
// before the one behind.
module Top;
  typedef int numbers_t[$];
  typedef int few_t[$:1];
  typedef few_t rows_t[$];
  typedef int sized_t[];
  typedef int keyed_t[int];
  typedef few_t fixed_t[2];
  typedef struct {
    int n;
    few_t q;
  } pair_t;
  typedef union tagged {
    int n;
    few_t q;
  } choice_t;

  string trace;
  int errors;

  function automatic int note(string name);
    trace = {trace, name};
    return 1;
  endfunction

  function automatic numbers_t made(string name);
    trace = {trace, name};
    return '{1, 2};
  endfunction

  function automatic int of_numbers(int first, numbers_t q, int last);
    return q.size();
  endfunction
  function automatic int of_few(int first, few_t q, int last);
    return q.size();
  endfunction
  function automatic int of_rows(int first, rows_t q, int last);
    return q.size();
  endfunction
  function automatic int of_sized(int first, sized_t q, int last);
    return q.size();
  endfunction
  function automatic int of_keyed(int first, keyed_t q, int last);
    return q.size();
  endfunction
  function automatic int of_fixed(int first, fixed_t q, int last);
    return q[0].size() + q[1].size();
  endfunction
  function automatic int of_pair(int first, pair_t p, int last);
    return p.q.size();
  endfunction
  function automatic int of_choice(int first, choice_t c, int last);
    return c.q.size();
  endfunction

  function automatic void check(
      string what, int size, int expected_size, string expected);
    if (trace != expected || size != expected_size) begin
      $display("%s ran as '%s' and held %0d, expected '%s' and %0d", what,
               trace, size, expected, expected_size);
      errors++;
    end
    trace = "";
  endfunction

  int size;

  initial begin
    size = of_numbers(note("a"), made("b"), note("c"));
    check("a queue", size, 2, "abc");
    size = of_few(note("a"), made("b"), note("c"));
    check("a queue given a bound", size, 2, "abc");
    size = of_numbers(note("a"), few_t'(made("b")), note("c"));
    check("a cast", size, 2, "abc");
    size = of_sized(note("a"), made("b"), note("c"));
    check("an array of another kind", size, 2, "abc");
    size = of_choice(note("a"), tagged q made("b"), note("c"));
    check("a tagged member", size, 2, "abc");

    size = of_pair(note("a"), '{note("b"), made("c")}, note("d"));
    check("a structure", size, 2, "abcd");
    size = of_fixed(note("a"), '{made("b"), made("c")}, note("d"));
    check("a fixed-size list", size, 4, "abcd");
    size = of_fixed(note("a"), '{default: made("b")}, note("c"));
    check("a fixed-size default", size, 4, "abc");

    size = of_numbers(note("a"), '{note("b"), note("c")}, note("d"));
    check("a queue's list", size, 2, "abcd");
    size = of_few(note("a"), '{note("b"), note("c")}, note("d"));
    check("a bounded queue's list", size, 2, "abcd");
    size = of_rows(note("a"), '{made("b"), made("c")}, note("d"));
    check("a list of queues", size, 2, "abcd");
    size = of_sized(note("a"), '{note("b"), note("c")}, note("d"));
    check("a dynamic array's list", size, 2, "abcd");
    size = of_keyed(note("a"), '{1: note("b"), 2: note("c")}, note("d"));
    check("an associative array's list", size, 2, "abcd");
    size = of_keyed(note("a"), '{1: note("b"), default: note("c")}, note("d"));
    check("an associative array's default", size, 1, "abcd");
    size = of_numbers(note("a"), '{2{note("b"), note("c")}}, note("d"));
    check("a queue's repeated list", size, 4, "abcd");
    size = of_sized(note("a"), '{2{note("b")}}, note("c"));
    check("a dynamic array's repeated list", size, 2, "abc");

    size = of_numbers(note("a"), {note("b"), made("c")}, note("d"));
    check("a queue's concatenation", size, 3, "abcd");
    size = of_few(note("a"), {note("b"), note("c")}, note("d"));
    check("a bounded queue's concatenation", size, 2, "abcd");
  end

  final begin
    if (errors != 0) $fatal(1, "%0d operands ran out of order", errors);
    $display("All checks passed");
  end
endmodule

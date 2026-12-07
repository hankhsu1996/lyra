// @reports: error
//
// Within a `foreach`, an index past the array's end is not eliminated (LRM
// 18.5.7.1): a constraint no guard keeps from reading an element the random
// array does not hold is an evaluation error, which generates an error and
// fails the call (LRM 18.5.12), so the call answers 0, leaves the array as it
// was (LRM 18.6.3), and the run goes on.
module Top;
  typedef bit [7:0] row_t[4];

  class Sorted;
    rand row_t a;
    constraint ascending { foreach (a[k]) a[k + 1] > a[k]; }
  endclass

  initial begin
    Sorted s;
    int answered;
    s = new;
    s.a = '{4, 3, 2, 1};
    $display("Ready for the report");
    answered = s.randomize();
    if (answered !== 0) $fatal(1, "randomize answered %0d", answered);
    if (s.a !== row_t'('{4, 3, 2, 1})) $fatal(1, "the array became %p", s.a);
    $display("All checks passed");
  end
endmodule

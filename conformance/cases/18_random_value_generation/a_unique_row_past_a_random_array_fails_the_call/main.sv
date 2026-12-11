// @reports: error
//
// A uniqueness constraint over a row of a random array names the row's leaf
// elements (LRM 18.5.4). Where a function's answer, settled before the call
// (LRM 18.5.11), places the row past the array, those are elements the random
// array does not hold, which no index check eliminates (LRM 18.5.7.1): the
// constraint is an evaluation error, which generates an error and fails the
// call (LRM 18.5.12), so the call answers 0, leaves the array as it was (LRM
// 18.6.3), and the run goes on.
module Top;
  typedef bit [3:0] rows_t[3][2];

  class PastRow;
    rand rows_t rows;
    int at = 5;
    constraint distinct { unique {rows[row()]}; }
    function int row();
      return at;
    endfunction
  endclass

  initial begin
    PastRow p;
    int answered;
    p = new;
    p.rows = '{'{1, 2}, '{3, 4}, '{5, 6}};
    $display("Ready for the report");
    answered = p.randomize();
    if (answered !== 0) $fatal(1, "randomize answered %0d", answered);
    if (p.rows !== rows_t'('{'{1, 2}, '{3, 4}, '{5, 6}}))
      $fatal(1, "the rows became %p", p.rows);
    $display("All checks passed");
  end
endmodule

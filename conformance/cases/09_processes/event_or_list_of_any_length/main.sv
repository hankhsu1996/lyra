// The occurrence of any one of the events an event control joins with `or` or
// a comma resumes the process, and any number of them can be joined, so each
// of 64 resumes it as each of two does (LRM 9.4.2.1). An event is an edge or a
// change of the value of an expression, whatever the expression is: a
// variable, an element an index selects, a sum.

// Events sharing a form: 64 of them, on the positions from `p`.
`define RISING(i) posedge clocks[i]
`define RISING4(p) `RISING(p), `RISING(p + 1), `RISING(p + 2), `RISING(p + 3)
`define RISING16(p) `RISING4(p), `RISING4(p + 4), `RISING4(p + 8), `RISING4(p + 12)
`define RISING64(p) `RISING16(p), `RISING16(p + 16), `RISING16(p + 32), `RISING16(p + 48)
`define SUM(i) values[i] + offsets[i]
`define SUMS4(p) `SUM(p), `SUM(p + 1), `SUM(p + 2), `SUM(p + 3)
`define SUMS16(p) `SUMS4(p), `SUMS4(p + 4), `SUMS4(p + 8), `SUMS4(p + 12)
`define SUMS64(p) `SUMS16(p), `SUMS16(p + 16), `SUMS16(p + 32), `SUMS16(p + 48)

module Top;
  bit clocks [64];
  int values [64];
  int offsets [64];
  int edges, changes;

  initial forever begin
    @(`RISING64(0));
    edges++;
  end

  initial forever begin
    @(`SUMS64(0));
    changes++;
  end

  initial begin
    #1;
    for (int i = 0; i < 64; i++) begin
      clocks[i] = 1;
      values[i] = i + 1;
      #1;
      if (edges !== i + 1)
        $fatal(1, "edges was %0d after the edge of %0d", edges, i);
      if (changes !== i + 1)
        $fatal(1, "changes was %0d after the change of %0d", changes, i);
    end
    clocks[63] = 0;
    #1;
    if (edges !== 64)
      $fatal(1, "edges was %0d after a falling edge, expected 64", edges);
    offsets[63]++;
    #1;
    if (changes !== 65)
      $fatal(1, "changes was %0d after an offset's change, expected 65",
             changes);
    $display("All checks passed");
    $finish;
  end
endmodule

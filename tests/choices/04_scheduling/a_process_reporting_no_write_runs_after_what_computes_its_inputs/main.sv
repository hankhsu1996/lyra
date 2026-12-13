// The standard leaves the order of the processes one change wakes open
// (LRM 4.7). Lyra runs a process that more than one source can wake after
// every process writing what it reads, and that holds of a process that writes
// nothing it can report: the reader here writes only through a class handle,
// where the storage a write reaches is known only as it runs (LRM 11.5.3), and
// it begins its wait after every writer has reported what it writes. Two writers
// stand between the change and it, so had it run as it was placed it would run
// before the second, read the old value, and run again.
class Counter;
  int runs;
endclass

module Top;
  logic a = 0;
  logic b, c;
  Counter counter = new;

  always_comb if ((c ^ a) !== 1'bx) counter.runs++;
  assign c = ~b;
  assign b = ~a;

  initial begin
    #1 counter.runs = 0;
    a = 1;
    #1;
    if (counter.runs != 1)
      $fatal(1, "the reader ran %0d times, expected 1", counter.runs);
    $display("All checks passed");
  end
endmodule

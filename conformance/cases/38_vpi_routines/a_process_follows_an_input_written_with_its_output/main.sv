// Foreign code called from an imported function returns before any process
// runs, and a cbNextSimTime callback runs in the Pre-Active region, before the
// active one (LRM 38.36.2, 4.5). So where it changes an input of a process and
// writes over the process's output, the process runs after both and writes its
// output again, however many earlier changes of the input left the output as it
// was. Where the input is given the value it has, the process does not run.
module Top;
  import "DPI-C" context function int put_both(int x);
  import "DPI-C" context function int put_both_next_time(int x);

  logic x = 1'b0, en = 1'b0, y;
  always @(x or en) y = x & en;

  int refused = 0;

  task automatic Toggle();
    repeat (40) #1 x = !x;
    #1;
  endtask

  task automatic Expect(string what, logic want);
    if (y !== want) $fatal(1, "%s: y was %b, expected %b", what, y, want);
  endtask

  initial begin
    Toggle();
    refused += put_both(int'(!x));
    #1 Expect("one call changing the input", 1'b0);

    Toggle();
    refused += put_both(int'(x));
    #1 Expect("one call keeping the input", 1'b1);

    Toggle();
    refused += put_both_next_time(int'(!x));
    #1;
    #1 Expect("one callback changing the input", 1'b0);

    Toggle();
    refused += put_both_next_time(int'(x));
    #1;
    #1 Expect("one callback keeping the input", 1'b1);

    if (refused !== 0) $fatal(1, "%0d calls were refused", refused);
    $display("All checks passed");
  end
endmodule

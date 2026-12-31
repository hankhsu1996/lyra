// An event moved into the active region from the inactive or the NBA region is
// moved only once the active region is empty (LRM 4.5). So a process an input
// change woke has run before a `#0` resumes and before a nonblocking update
// lands, and what either then writes over the process's output stands, however
// many earlier changes of the input left the output as it was.
module Top;
  logic x = 1'b0, en = 1'b0;
  logic after_zero_delay, by_an_update;

  always @(x or en) after_zero_delay = x & en;
  always @(x or en) by_an_update = x & en;

  task automatic Toggle();
    repeat (40) #1 x = !x;
    #1;
  endtask

  task automatic Expect(string what, logic got, logic want);
    if (got !== want) $fatal(1, "%s was %b, expected %b", what, got, want);
  endtask

  initial begin
    Toggle();
    x = !x;
    by_an_update <= 1'b1;
    #0 after_zero_delay = 1'b1;
    #1;
    Expect("written after a zero delay", after_zero_delay, 1'b1);
    Expect("written by an update", by_an_update, 1'b1);

    $display("All checks passed");
  end
endmodule

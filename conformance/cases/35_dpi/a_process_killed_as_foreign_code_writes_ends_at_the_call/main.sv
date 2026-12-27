// @reports-none: error
//
// A variable foreign code writes through an exported function may be the event a
// covergroup is sampled on, and that sampling may kill the process whose call
// entered the foreign code (LRM 9.7, 19.3). The foreign frame returns of its own
// accord, as it does from a call a disable ended (LRM 35.9), and the process ends
// at the import call: no statement after it runs, and it is KILLED.
module Top;
  import "DPI-C" context function int writes(input int value);
  import "DPI-C" function int times_returned();
  export "DPI-C" function write_it;

  int written = 0;
  int went_on = 0;
  process caller;

  function void write_it(input int value);
    written = value;
  endfunction

  function automatic int end_the_caller();
    caller.kill();
    return 0;
  endfunction

  covergroup by_write @(written);
    coverpoint end_the_caller();
  endgroup
  by_write on_write = new;

  initial begin
    caller = process::self();
    #1 void'(writes(5));
    went_on = 1;
  end

  initial begin
    #10;
    if (written !== 5) $fatal(1, "written is %0d, expected 5", written);
    if (times_returned() !== 1)
      $fatal(1, "the foreign call returned %0d times", times_returned());
    if (went_on !== 0) $fatal(1, "the process went on past the call");
    if (caller.status() != process::KILLED)
      $fatal(1, "the process is %0d, not KILLED", caller.status());
    $display("All checks passed");
  end
endmodule

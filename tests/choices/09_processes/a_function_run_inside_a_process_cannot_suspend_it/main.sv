// @reports: error
//
// It shall be an error for a function to call suspend() on the current process
// (LRM 9.7). A covergroup is sampled as its event is triggered (LRM 19.3), and
// the standard does not say which process its sampling runs as. Lyra samples it
// as though the process triggering the event had called sample(), so a
// function its coverpoint calls runs in that process, which is the current
// process there, and suspending it is that error. This case holds Lyra to
// that.
module Top;
  bit a;
  event e;
  process p;

  function automatic int stop_it();
    if (p != null) p.suspend();
    return 0;
  endfunction

  covergroup cg @(e);
    cp: coverpoint stop_it();
  endgroup
  cg g = new;

  always @(a) begin
    p = process::self();
    $display("Ready for the report");
    -> e;
    $display("All checks passed");
  end

  initial #1 a = 1;
endmodule

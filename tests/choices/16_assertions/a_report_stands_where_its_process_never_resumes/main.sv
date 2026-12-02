// @reports: error line=21 message="from the procedure that stops only at its head"
// @reports: error line=28 message="from the procedure that stops elsewhere too"
//
// A process reaches a deferred assertion flush point as it resumes execution
// from an event control (LRM 16.4.2), not as what it waits for happens, and
// being killed is none of the flush points that clause lists. So a process
// woken and then killed before it resumes keeps the report it queued before.
// A tool may let the woken processes resume between the statement that wakes
// them and the kill (LRM 4.7); Lyra runs a procedure's statements up to its
// next timing control as one event, so here they are killed before they
// resume, and each report matures. This case holds Lyra to that.
module Top;
  bit a;
  bit never;
  process head;
  process elsewhere;

  always @(a) begin
    head = process::self();
    a1: assert #0 (a == 0)
    else $error("from the procedure that stops only at its head");
  end

  always begin
    @(a);
    elsewhere = process::self();
    a2: assert #0 (a == 0)
    else $error("from the procedure that stops elsewhere too");
    if (never) #1;
  end

  initial begin
    $display("Ready for the report");
    #1 a = 1;
    #0;
    // Each procedure ran and queued a failing report; this change wakes them
    // again, and each is killed before it resumes.
    a = 0;
    head.kill();
    elsewhere.kill();
    #1;
    $display("All checks passed");
  end
endmodule

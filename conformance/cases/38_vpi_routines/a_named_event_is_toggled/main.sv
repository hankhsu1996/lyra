// `vpi_put_value` on a named event toggles it, as the design's own trigger
// does (LRM 38.34, 15.5.1): it wakes what waits on it and makes its
// `triggered` property true for the rest of the time slot, whether or not a
// value is handed, and an element of an array of them is toggled alone.
module Top;
  import "DPI-C" context function void toggle();

  event ev;
  event evs[2];
  int woken = 0;
  int woken_element = 0;
  int woken_other = 0;
  bit triggered = 0;

  always @ev woken++;
  always @(evs[1]) woken_element++;
  always @(evs[0]) woken_other++;

  initial begin
    #1 toggle();
    triggered = ev.triggered;
    #1;
  end

  final begin
    if (woken !== 2) $fatal(1, "the event woke %0d times", woken);
    if (!triggered) $fatal(1, "the event is not triggered");
    if (woken_element !== 1)
      $fatal(1, "the element woke %0d times", woken_element);
    if (woken_other !== 0)
      $fatal(1, "the other element woke %0d times", woken_other);
    $display("All checks passed");
  end
endmodule

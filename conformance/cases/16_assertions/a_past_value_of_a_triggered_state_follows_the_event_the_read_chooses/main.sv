// The past value of an automatic variable is its current value (LRM 16.5.1),
// so an operand reading the triggered state of an event an automatic index or
// an automatic event variable names answers, for the event it names where the
// operand is read, with that event's state in the Postponed region of the past
// tick's time step. A virtual interface names its instance as the handle was at
// that tick (LRM 25.9).
interface Bus;
  event ev;
endinterface

module Top;
  bit clk = 0;
  int tick = 0;
  event evs[3];
  Bus buses[2] ();
  virtual Bus vif = buses[1];

  int seen = 0;
  always @(posedge clk) begin
    tick++;
    // The tick 2 is the one whose step triggers `evs[1]` and `buses[1].ev`.
    for (int i = 0; i < 3; i++) begin
      automatic event one = evs[i];
      if ($past(evs[i].triggered) !== (tick == 3 && i == 1)) begin
        $fatal(1, "evs[%0d] at tick %0d", i, tick);
      end
      if ($past(one.triggered) !== (tick == 3 && i == 1)) begin
        $fatal(1, "one of evs[%0d] at tick %0d", i, tick);
      end
      seen++;
    end
    if ($past(vif.ev.triggered) !== (tick == 3)) $fatal(1, "vif at %0d", tick);
  end

  initial begin
    repeat (4) begin
      #1 clk = 1;
      #0;
      if (tick == 2) begin
        -> evs[1];
        -> buses[1].ev;
      end
      #1 clk = 0;
    end
    if (seen != 12) $fatal(1, "%0d read, expected 12", seen);
    $display("All checks passed");
  end
endmodule

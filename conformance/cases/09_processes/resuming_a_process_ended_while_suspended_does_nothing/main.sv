// A suspended process can be ended (LRM 9.7), and once it has ended it is not
// suspended, so resuming it has no effect: it stays KILLED and nothing of it
// runs. That holds whatever ended it -- a kill, a disable fork (LRM 9.6.3) or a
// disable of a block it was started in (LRM 9.6.2) -- and for a procedure
// waiting at its head as for one waiting inside its body.
module Top;
  localparam int kKilled = 0;
  localparam int kKilledAtItsHead = 1;
  localparam int kDisabledFork = 2;
  localparam int kDisabledBlock = 3;

  process ended[4];
  int ran_on = 0;

  initial begin
    ended[kKilled] = process::self();
    #10 ran_on = ran_on + 1;
  end

  bit a = 0;
  always @(a) begin
    if (ended[kKilledAtItsHead] != null) ran_on = ran_on + 1;
    ended[kKilledAtItsHead] = process::self();
  end

  initial begin
    #1 a = 1;
    #1;
    ended[kKilled].suspend();
    ended[kKilled].kill();
    ended[kKilled].resume();
    ended[kKilledAtItsHead].suspend();
    ended[kKilledAtItsHead].kill();
    ended[kKilledAtItsHead].resume();
    a = 0;
  end

  initial begin
    fork
      begin
        ended[kDisabledFork] = process::self();
        #10 ran_on = ran_on + 1;
      end
    join_none
    #2;
    ended[kDisabledFork].suspend();
    disable fork;
    ended[kDisabledFork].resume();
  end

  initial begin
    begin : around
      fork
        begin
          ended[kDisabledBlock] = process::self();
          #10 ran_on = ran_on + 1;
        end
      join_none
      #2;
      ended[kDisabledBlock].suspend();
      disable around;
    end
    ended[kDisabledBlock].resume();
  end

  initial begin
    #20;
    foreach (ended[i]) begin
      if (ended[i].status() != process::KILLED)
        $fatal(1, "process %0d is %0d, not KILLED", i, ended[i].status());
    end
    if (ran_on !== 0) $fatal(1, "%0d ended processes ran on", ran_on);
    $display("All checks passed");
  end
endmodule

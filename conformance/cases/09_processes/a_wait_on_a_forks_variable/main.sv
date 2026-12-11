// A variable a fork-join block declares is a variable of the block, so a wait
// statement or an event control in one of its processes watches it, and a
// write to it by another process of the same block wakes the wait (LRM 9.3.2,
// 9.4.2, 9.4.3). The same holds where the variable is the index of the element
// waited on, an element of a variable array or a member reached through an
// element of a virtual interface array, and in a class task.
interface Lane;
  logic ready = 0;
endinterface

module Top;
  Lane lane0 ();
  Lane lane1 ();
  virtual Lane lanes[2];
  int vals[2];
  int pulses[2];
  int wait_time = -1;
  int event_saw = -1;
  int val_time[2] = '{-1, -1};
  int pulse_saw = -1;
  int lane_time[2] = '{-1, -1};

  class Watcher;
    int wait_time = -1;
    int lane_time = -1;

    task automatic run(virtual Lane watched[2]);
      fork
        automatic int j = 0;
        automatic int which = 1;
        begin
          wait (j == 2);
          wait_time = $time;
        end
        begin
          wait (watched[which].ready === 1'b1);
          lane_time = $time;
        end
        begin
          #3 j = 2;
        end
      join
    endtask
  endclass

  initial begin
    automatic Watcher watcher = new;
    lanes[0] = lane0;
    lanes[1] = lane1;

    fork
      automatic int j = 0;
      begin
        wait (j == 3);
        wait_time = $time;
      end
      begin
        #4 j = 3;
      end
    join

    fork
      automatic int e = 0;
      begin
        @(e);
        event_saw = e;
      end
      begin
        #2 e = 7;
      end
    join

    for (int i = 0; i < 2; i++)
      fork
        automatic int j = i;
        begin
          wait (vals[j] == 1);
          val_time[j] = $time;
        end
        begin
          wait (lanes[j].ready === 1'b1);
          lane_time[j] = $time;
        end
      join_none

    fork
      automatic int j = 1;
      begin
        @(pulses[j]);
        pulse_saw = pulses[j];
      end
    join_none

    fork
      watcher.run(lanes);
    join_none

    #2 vals[1] = 1;
    pulses[0] = 4;
    pulses[1] = 8;
    #3 lane0.ready = 1;
    vals[0] = 1;
    #1 lane1.ready = 1;
    #10;

    if (wait_time !== 4)
      $fatal(1, "a wait on the fork's variable woke at %0d, expected 4",
             wait_time);
    if (event_saw !== 7)
      $fatal(1, "an event control on the fork's variable saw %0d, expected 7",
             event_saw);
    if (val_time[0] !== 11 || val_time[1] !== 8)
      $fatal(1, "waits on vals[j] woke at %0d and %0d, expected 11 and 8",
             val_time[0], val_time[1]);
    if (pulse_saw !== 8)
      $fatal(1, "an event control on pulses[j] saw %0d, expected 8",
             pulse_saw);
    if (lane_time[0] !== 11 || lane_time[1] !== 12)
      $fatal(1, "waits on lanes[j] woke at %0d and %0d, expected 11 and 12",
             lane_time[0], lane_time[1]);
    if (watcher.wait_time !== 9)
      $fatal(1, "a class task's wait woke at %0d, expected 9",
             watcher.wait_time);
    if (watcher.lane_time !== 12)
      $fatal(1, "a class task's wait on a lane woke at %0d, expected 12",
             watcher.lane_time);
    $display("All checks passed");
  end
endmodule

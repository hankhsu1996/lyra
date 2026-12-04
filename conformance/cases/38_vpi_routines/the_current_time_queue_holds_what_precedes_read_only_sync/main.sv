// An iteration of the time queues returns the current one while the time slot
// holds events ahead of its read-only synchronization (LRM 37.81). Two
// processes resumed by a zero delay are two Inactive events, moved into the
// Active region together (LRM 4.5); two processes delayed to one later time are
// two Active events of that time, and two program processes two Reactive ones,
// each region run where it stands. So of each pair, whichever asks first finds
// the other still ahead of read-only synchronization, in whatever order the two
// run (LRM 4.7).
`timescale 1ns / 1ns

program Asker;
  import "DPI-C" context function int current_time_is_queued();

  initial begin
    #3;
    Top.seen_in_reactive_by_a = current_time_is_queued();
  end

  initial begin
    #3;
    Top.seen_in_reactive_by_b = current_time_is_queued();
  end
endprogram

module Top;
  import "DPI-C" context function int current_time_is_queued();

  int seen_by_a = -1;
  int seen_by_b = -1;
  int seen_in_active_by_a = -1;
  int seen_in_active_by_b = -1;
  int seen_in_reactive_by_a = -1;
  int seen_in_reactive_by_b = -1;

  Asker asker();

  initial begin
    #1;
    #0;
    seen_by_a = current_time_is_queued();
  end

  initial begin
    #1;
    #0;
    seen_by_b = current_time_is_queued();
  end

  initial begin
    #2;
    seen_in_active_by_a = current_time_is_queued();
  end

  initial begin
    #2;
    seen_in_active_by_b = current_time_is_queued();
  end

  final begin
    if (seen_by_a == -1 || seen_by_b == -1)
      $fatal(1, "a process never asked for the time queues");
    if (seen_by_a != 1 && seen_by_b != 1)
      $fatal(1, "neither process found the current time queue");
    if (seen_in_active_by_a == -1 || seen_in_active_by_b == -1)
      $fatal(1, "a process in the Active region never asked");
    if (seen_in_active_by_a != 1 && seen_in_active_by_b != 1)
      $fatal(1, "neither process in the Active region found the current time");
    if (seen_in_reactive_by_a == -1 || seen_in_reactive_by_b == -1)
      $fatal(1, "a program process never asked");
    if (seen_in_reactive_by_a != 1 && seen_in_reactive_by_b != 1)
      $fatal(1, "neither program process found the current time");
    $display("All checks passed");
  end
endmodule

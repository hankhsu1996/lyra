// A force overrides what a variable is given until a release (LRM 10.6.2). A
// procedural write made meanwhile is lost, and the variable keeps the forced
// value once released. What a continuous assignment drives meanwhile is shown
// once released. Only a write that changes the value a variable shows is an
// update event (LRM 4.3), so nothing waiting on the variable resumes at any
// other (LRM 9.4.2), and a sampled read answers what the variable held before
// the time step's first change (LRM 16.5.1). Each instance runs one order of
// five of these: write 1, write 2, force 1, force 2, release. Together they run
// every order, each on variables nothing touched before, and hold what each
// variable shows, and how often each kind of wait resumed, to the two values
// the rules name: the one shown and the one the driver gives.
module One(output logic finished);
  parameter int Order = 0;

  logic [1:0] source = 0;
  logic [1:0] driven;
  logic [1:0] written = 0;
  logic [1:0] waited_whole = 0;
  logic [1:0] sampled = 0;
  assign driven = source;

  int driven_changes, driven_rises, written_changes, written_rises;
  int whole_changes, sampled_changes;
  always @(driven) driven_changes++;
  always @(posedge driven[0]) driven_rises++;
  always @(written) written_changes++;
  always @(posedge written[0]) written_rises++;
  always @(waited_whole) whole_changes++;
  always @(sampled) sampled_changes++;

  logic [1:0] drives, shows_driven, shows_written, previous;
  int expected_driven, expected_driven_rises;
  int expected_written, expected_written_rises;
  bit forced;
  int left, step;

  initial begin
    finished = 0;
    #1;
    driven_changes = 0;
    driven_rises = 0;
    written_changes = 0;
    written_rises = 0;
    whole_changes = 0;
    sampled_changes = 0;
    drives = 0;
    shows_driven = 0;
    shows_written = 0;
    left = Order;
    for (int i = 0; i < 5; i++) begin
      #1;
      step = left % 5;
      left = left / 5;
      case (step)
        0, 1: begin
          source = 2'(step + 1);
          written = 2'(step + 1);
          waited_whole = 2'(step + 1);
          sampled = 2'(step + 1);
        end
        2: begin
          force driven = 2'd1;
          force written = 2'd1;
          force waited_whole = 2'd1;
          force sampled = 2'd1;
        end
        3: begin
          force driven = 2'd2;
          force written = 2'd2;
          force waited_whole = 2'd2;
          force sampled = 2'd2;
        end
        default: begin
          release driven;
          release written;
          release waited_whole;
          release sampled;
        end
      endcase
      if ($sampled(sampled) !== shows_written)
        $fatal(1, "order %0d step %0d: sampled %0d, expected %0d", Order, i,
               $sampled(sampled), shows_written);

      previous = shows_driven;
      case (step)
        0, 1: begin
          drives = 2'(step + 1);
          if (!forced) shows_driven = drives;
        end
        2, 3: shows_driven = 2'(step - 1);
        default: shows_driven = drives;
      endcase
      if (shows_driven != previous) expected_driven++;
      if (shows_driven[0] && !previous[0]) expected_driven_rises++;

      previous = shows_written;
      case (step)
        0, 1: if (!forced) shows_written = 2'(step + 1);
        2, 3: shows_written = 2'(step - 1);
        default: ;
      endcase
      if (shows_written != previous) expected_written++;
      if (shows_written[0] && !previous[0]) expected_written_rises++;

      if (step > 1) forced = step < 4;
      #1;
      if (driven !== shows_driven)
        $fatal(1, "order %0d step %0d: driven %0d, expected %0d", Order, i,
               driven, shows_driven);
      if (written !== shows_written || waited_whole !== shows_written
          || sampled !== shows_written)
        $fatal(1, "order %0d step %0d: written %0d %0d %0d, expected %0d",
               Order, i, written, waited_whole, sampled, shows_written);
      if (driven_changes != expected_driven
          || driven_rises != expected_driven_rises)
        $fatal(1, "order %0d step %0d: driven woke %0d and %0d, not %0d and %0d",
               Order, i, driven_changes, driven_rises, expected_driven,
               expected_driven_rises);
      if (written_changes != expected_written
          || written_rises != expected_written_rises
          || whole_changes != expected_written
          || sampled_changes != expected_written)
        $fatal(1, "order %0d step %0d: written woke %0d %0d %0d %0d, not %0d, %0d",
               Order, i, written_changes, written_rises, whole_changes,
               sampled_changes, expected_written, expected_written_rises);
    end
    finished = 1;
  end
endmodule

module Top;
  logic [3124:0] finished;
  for (genvar i = 0; i < 3125; i++) begin : g_order
    One #(.Order(i)) one(.finished(finished[i]));
  end

  initial begin
    #100;
    if (finished !== '1)
      $fatal(1, "%0d orders ran to their end, expected 3125",
             $countones(finished));
    $display("All checks passed");
  end
endmodule

// `$past` answers with a tick strictly prior to the time step it is asked in
// (LRM 16.9.3), so it is one value through the whole of a step its clock ticks
// in, whichever region asks: a procedure in the Active region, the action block
// of an assertion and a program in the Reactive region (LRM 16.14.1, 24.3.1),
// and a `$fstrobe` in the Postponed region (LRM 21.3.2), whichever of those
// three made it. A generate block and a program keep the ticks of their own
// sampled value functions as a module does.
package Checks;
  // At the tick k of four the value a tick before is k.
  task automatic ExpectSeen(string what, int seen[$]);
    if (seen.size() != 4) $fatal(1, "%s: %0d values", what, seen.size());
    foreach (seen[k]) begin
      if (seen[k] !== k) $fatal(1, "%s: %0d, expected %0d", what, seen[k], k);
    end
  endtask

  task automatic ExpectWritten(string name, int written);
    int seen[$];
    int file;
    int value;
    $fclose(written);
    file = $fopen(name, "r");
    while ($fscanf(file, "%d", value) == 1) seen.push_back(value);
    $fclose(file);
    ExpectSeen(name, seen);
  endtask
endpackage

program Reader (
    input logic clk, input int v, input logic over, output int held);
  int seen[$];
  int file;
  int passes = 0;
  assert property (@(posedge clk) $past(v) == v - 1) passes++;
  initial begin
    file = $fopen("program.txt", "w");
    repeat (4) begin
      @(posedge clk);
      seen.push_back($past(v, 1, 1, @(posedge clk)));
      $fstrobe(file, "%0d", $past(v, 1, 1, @(posedge clk)));
    end
    #1;
    Checks::ExpectSeen("program", seen);
    Checks::ExpectWritten("program.txt", file);
    held = passes;
    // The run ends once every program has (LRM 24.7).
    wait (over);
  end
endprogram

module Top;
  logic clk = 0;
  int v = 0;
  logic over = 0;
  int seen_in_procedure[$];
  int seen_in_action[$];
  int procedure_file, action_file;

  always @(posedge clk) begin
    seen_in_procedure.push_back($past(v, 1, 1, @(posedge clk)));
    $fstrobe(procedure_file, "%0d", $past(v, 1, 1, @(posedge clk)));
  end

  assert property (@(posedge clk) 1) begin
    seen_in_action.push_back($past(v));
    $fstrobe(action_file, "%0d", $past(v));
  end

  int two_back[2] = '{default: 0};
  for (genvar i = 0; i < 2; i++) begin : each
    int scaled;
    assign scaled = v * (i + 1);
    assert property (@(posedge clk) 1) two_back[i] += $past(scaled, 2);
  end

  int held;
  Reader reader (clk, v, over, held);

  initial begin
    procedure_file = $fopen("procedure.txt", "w");
    action_file = $fopen("action.txt", "w");
    // `v` is k + 1 at the tick k, and 0 before the first.
    for (int k = 0; k < 4; k++) begin
      #1 v = k + 1;
      #1 clk = 1;
      #1 clk = 0;
    end
    #1;
    Checks::ExpectSeen("procedure", seen_in_procedure);
    Checks::ExpectSeen("action", seen_in_action);
    Checks::ExpectWritten("procedure.txt", procedure_file);
    Checks::ExpectWritten("action.txt", action_file);
    if (held !== 4) $fatal(1, "held: %0d, expected 4", held);
    // Two ticks back the values are 0, 0, 1 and 2.
    if (two_back[0] !== 3) $fatal(1, "each[0]: %0d, expected 3", two_back[0]);
    if (two_back[1] !== 6) $fatal(1, "each[1]: %0d, expected 6", two_back[1]);
    $display("All checks passed");
    over = 1;
  end
endmodule

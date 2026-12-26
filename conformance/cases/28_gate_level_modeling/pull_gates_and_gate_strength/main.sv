// A pullup places a 1 on the net it is connected to and a pulldown a 0, at pull
// strength unless the instance states another, and reads nothing (LRM 28.10).
// Every other gate drives at strong unless it states its strength of a 0 and
// of a 1, and a highz strength makes that value a z (LRM 28.3.2).
module Top;
  logic a, b;

  // A pull outweighs a weak driver and is outweighed by a strong one.
  wire pulled_up, pulled_down, overdriven;
  pullup (pulled_up);
  assign (weak0, weak1) pulled_up = 1'b0;
  pulldown (pulled_down);
  assign (weak0, weak1) pulled_down = 1'b1;
  pullup (overdriven);
  assign overdriven = 1'b0;

  // A net nothing else drives shows its pull.
  wire alone_up, alone_down;
  pullup p_up (alone_up);
  pulldown p_down (alone_down);

  // An array of pulls places its value on every bit of a vector net.
  wire [3:0] pulled_vector;
  pullup pulls[3:0] (pulled_vector);
  assign pulled_vector[1] = 1'b0;

  // A pull stated at weak ties a weak driver of the other value.
  wire weak_pull;
  pulldown (weak0) (weak_pull);
  assign (weak0, weak1) weak_pull = 1'b1;

  // A pull stated at strong outweighs a pull of the other value.
  wire strong_pull;
  pullup (strong1) (strong_pull);
  pulldown (strong_pull);

  // A gate stated at weak is outweighed by a pull, and one stated at supply
  // outweighs a strong driver.
  wire weak_gate, supply_gate;
  and (weak0, weak1) (weak_gate, a, b);
  pulldown (weak_gate);
  or (supply0, supply1) (supply_gate, a, b);
  assign supply_gate = 1'b1;

  // An open-collector nor: a z in place of each 1, which a pull then decides.
  wire open_collector;
  nor (highz1, strong0) n1 (open_collector, a, b);
  pullup (open_collector);
  wire open_alone;
  nor (highz1, strong0) n2 (open_alone, a, b);
  // A variable keeps no strength, so it takes the z the gate outputs.
  logic open_variable;
  nor (highz1, strong0) n3 (open_variable, a, b);

  int failures = 0;

  task automatic expect_bit(string what, logic seen, logic expected);
    if (seen !== expected) begin
      $display("%s was %b, expected %b", what, seen, expected);
      failures++;
    end
  endtask

  initial begin
    a = 1'b1;
    b = 1'b1;
    #1;
    expect_bit("pulled_up", pulled_up, 1'b1);
    expect_bit("pulled_down", pulled_down, 1'b0);
    expect_bit("overdriven", overdriven, 1'b0);
    expect_bit("alone_up", alone_up, 1'b1);
    expect_bit("alone_down", alone_down, 1'b0);
    if (pulled_vector !== 4'b1101) begin
      $display("pulled_vector was %b, expected 1101", pulled_vector);
      failures++;
    end
    expect_bit("weak_pull", weak_pull, 1'bx);
    expect_bit("strong_pull", strong_pull, 1'b1);
    expect_bit("weak_gate", weak_gate, 1'b0);
    expect_bit("supply_gate driving 1", supply_gate, 1'b1);
    expect_bit("open_collector driving 0", open_collector, 1'b0);
    expect_bit("open_alone driving 0", open_alone, 1'b0);
    expect_bit("open_variable driving 0", open_variable, 1'b0);
    a = 1'b0;
    b = 1'b0;
    #1;
    expect_bit("supply_gate driving 0", supply_gate, 1'b0);
    expect_bit("open_collector driving z", open_collector, 1'b1);
    expect_bit("open_alone driving z", open_alone, 1'bz);
    expect_bit("open_variable driving z", open_variable, 1'bz);
  end

  final begin
    if (failures != 0) $fatal(1, "%0d checks failed", failures);
    $display("All checks passed");
  end
endmodule

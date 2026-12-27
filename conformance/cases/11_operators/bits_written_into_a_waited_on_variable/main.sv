// A write of some bits of a variable changes the positions it names that the
// variable has and no other (LRM 11.5.1), and is an event for a process waiting
// on bits exactly where one of those bits changed (LRM 9.4.2). A position with
// an unknown bit, or one outside the variable, writes nothing, and a variable
// of a two-state type holds 0 where x or z is written into it (LRM 6.3.1). So
// for variables of many widths, of two states and of four, each step writes one
// part and then holds the variable, and the waits that ran, against what
// writing the positions one at a time says they are.
module Written #(
    parameter int W = 8,
    parameter type element_t = logic
) ();
  typedef element_t [W-1:0] word_t;
  localparam int Half = W / 2;

  word_t v = '0;
  word_t model = '0;
  word_t held;
  int whole = 0, low = 0, high = 0, last_rises = 0;

  always @(v) whole++;
  always @(v[Half-1:0]) low++;
  always @(v[W-1:Half]) high++;
  always @(posedge v[W-1]) last_rises++;

  // The model's positions `start` to `start + count - 1` that it has.
  function automatic void put(integer start, int count, logic [3:0] bits);
    if ($isunknown(start)) return;
    for (int i = 0; i < count; i++)
      if (start + i >= 0 && start + i < W) model[start+i] = bits[i];
  endfunction

  function automatic logic rises(logic from, logic to);
    return from !== to && (from === 1'b0 || to === 1'b1);
  endfunction

  task automatic settle(string what);
    #1;
    if (v !== model) $fatal(1, "%m %s left %b, expected %b", what, v, model);
    if (whole !== int'(held !== model))
      $fatal(1, "%m %s woke the whole's wait %0d times", what, whole);
    if (low !== int'(held[Half-1:0] !== model[Half-1:0]))
      $fatal(1, "%m %s woke the low half's wait %0d times", what, low);
    if (high !== int'(held[W-1:Half] !== model[W-1:Half]))
      $fatal(1, "%m %s woke the high half's wait %0d times", what, high);
    if (last_rises !== int'(rises(held[W-1], model[W-1])))
      $fatal(1, "%m %s woke the last bit's wait %0d times", what, last_rises);
    begin_step();
  endtask

  function automatic void begin_step();
    held = model;
    {whole, low, high, last_rises} = '0;
  endfunction

  task automatic run();
    integer nowhere = 'x;
    #1 begin_step();
    v[0] = 1'b1;
    put(0, 1, 4'b0001);
    settle("the first bit");
    v[W-1] = 1'b1;
    put(W - 1, 1, 4'b0001);
    settle("the last bit");
    v[W-1] = 1'b1;
    settle("the last bit as it was");
    v[W-1:W-3] = 3'b0x1;
    put(W - 3, 3, 4'b00x1);
    settle("a range at the top");
    v[Half-:2] <= 2'bz1;
    put(Half - 1, 2, 4'b00z1);
    settle("a range across the middle");
    for (int at = -5; at <= W + 1; at++) begin
      logic [3:0] bits = 4'(at * 7 + 9);
      v[at+:4] = bits;
      put(at, 4, bits);
      settle($sformatf("four bits at %0d", at));
      v[at] <= ~bits[0];
      put(at, 1, {3'b0, ~bits[0]});
      settle($sformatf("the bit at %0d", at));
    end
    v[nowhere] = 1'b1;
    v[nowhere+:4] = 4'hf;
    settle("an unknown position");
    v[W-2] = 1'bx;
    put(W - 2, 1, 4'b000x);
    settle("an unknown value");
    v[W-1] = 1'bz;
    put(W - 1, 1, 4'b000z);
    settle("a high-impedance value");
  endtask
endmodule

module Top;
  localparam int Widths[10] = '{4, 7, 8, 13, 16, 27, 32, 45, 64, 100};
  int done = 0;

  for (genvar i = 0; i < 10; i++) begin : widths
    Written #(.W(Widths[i]), .element_t(bit)) two_state ();
    Written #(.W(Widths[i]), .element_t(logic)) four_state ();
    initial begin
      two_state.run();
      four_state.run();
      done++;
    end
  end

  initial begin
    wait (done == 10);
    $display("All checks passed");
    $finish;
  end
endmodule

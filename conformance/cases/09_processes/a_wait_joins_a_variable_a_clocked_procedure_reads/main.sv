// An event control is satisfied by the next change of what it watches after it
// is reached (LRM 9.4.2), whatever else reads that variable. So a process that
// comes to wait for a variable a clocked procedure reads is resumed by the next
// change, whether the wait began before an edge of the clock or after it, for
// any change, for an edge of one bit or for a change of one part, and the
// procedure goes on reading what the variable holds at each edge.
module Top;
  typedef struct {
    int first;
    int second;
  } pair_t;

  logic clk = 0;
  int whole = 0, bits = 0, both = 0;
  pair_t parts = '{0, 0};
  int whole_out, bits_out, both_out, parts_out;

  always @(posedge clk) whole_out <= whole;
  always @(posedge clk) bits_out <= bits;
  always @(posedge clk) both_out <= both;
  always @(posedge clk) parts_out <= parts.first + parts.second;

  int resumed_whole = 0, resumed_bits = 0, resumed_both = 0, resumed_parts = 0;

  task automatic Expect(string what, int cycle, int got, int wanted);
    if (got !== wanted)
      $fatal(1, "%s was %0d in cycle %0d, expected %0d", what, got, cycle, wanted);
  endtask

  task automatic BeginWaiting();
    fork
      begin
        @(whole);
        resumed_whole++;
      end
      begin
        @(posedge bits[0]);
        resumed_bits++;
      end
      begin
        @(both);
        resumed_both++;
      end
      begin
        @(both);
        resumed_both++;
      end
      begin
        @(parts.second);
        resumed_parts++;
      end
    join_none
  endtask

  task automatic Tick();
    #1 clk = 1;
    #1 clk = 0;
  endtask

  initial begin
    for (int cycle = 1; cycle <= 24; cycle++) begin
      // A run of cycles where nothing moves comes before every fourth.
      if (cycle % 4 == 0) repeat (3) Tick();
      // The first wait of all begins after an edge, so the procedure reads the
      // variable before anything waits for it.
      if (cycle % 2 == 1) begin
        Tick();
        BeginWaiting();
      end else begin
        BeginWaiting();
        Tick();
      end
      #1;
      Expect("waits resumed by nothing", cycle,
             resumed_whole + resumed_bits + resumed_both + resumed_parts, 5 * (cycle - 1));
      whole = cycle;
      bits = 2 * cycle + 1;
      both = 3 * cycle;
      parts.second = 4 * cycle;
      #1;
      Expect("waits for a variable", cycle, resumed_whole, cycle);
      Expect("waits for an edge of a bit", cycle, resumed_bits, cycle);
      Expect("two waits for a variable", cycle, resumed_both, 2 * cycle);
      Expect("waits for a member", cycle, resumed_parts, cycle);
      bits = 2 * cycle;
      Tick();
      Expect("the whole variable", cycle, whole_out, cycle);
      Expect("the variable with a bit waited for", cycle, bits_out, 2 * cycle);
      Expect("the variable two wait for", cycle, both_out, 3 * cycle);
      Expect("the members", cycle, parts_out, 4 * cycle);
    end
    $display("All checks passed");
  end
endmodule

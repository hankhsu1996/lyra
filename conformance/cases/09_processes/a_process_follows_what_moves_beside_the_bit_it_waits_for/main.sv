// A process triggered by a bit reads whatever else it names as it finds it
// then, wherever the bit lies: a variable, a bit of a vector, a member of a
// structure, an element, a net, a port or a variable of an interface (LRM
// 9.4.2, 10.3.2). What moves beside the bit in the same vector is read at the
// bit's next change though it triggers nothing, whether the procedure's text
// names it or a function it calls does, and a target another process wrote is
// written again at the bit's next change. A procedure waiting on a whole vector
// runs whichever of its bits moves, though it reads one of them.
interface Wires;
  logic gate;
endinterface

module Behind #(int COUNT = 1) (
    input logic gate,
    input logic [3:0] a
);
  logic [3:0] y[COUNT];
  for (genvar i = 0; i < COUNT; i++) begin : cell_of
    always_latch if (gate) y[i] = a;
  end
endmodule

module Places #(int COUNT = 1);
  typedef struct packed {
    logic [1:0] pad;
    logic gate;
    logic [2:0] rest;
  } packed_t;
  typedef struct {
    int pad;
    logic gate;
  } unpacked_t;

  logic scalar;
  logic [7:0] vector;
  packed_t in_packed;
  unpacked_t in_unpacked;
  logic element[4];
  wire net;
  logic net_source;
  Wires wires ();
  assign net = net_source;

  logic [3:0] a;
  logic [3:0] y_scalar[COUNT], y_vector[COUNT], y_packed[COUNT];
  logic [3:0] y_unpacked[COUNT], y_element[COUNT], y_net[COUNT];
  logic [3:0] y_interface[COUNT];

  // Triggered by one bit of a vector, reading another beside it.
  logic [7:0] beside;
  logic y_beside[COUNT], y_within[COUNT];
  function automatic logic Both();
    return beside[3] & beside[5];
  endfunction

  // Written here too, by the test.
  logic [3:0] shared[COUNT];
  logic y_whole[COUNT];

  // Waited on whole, with one bit of it read.
  logic [1:0] whole;
  logic enable;

  Behind #(COUNT) behind_scalar (.gate(scalar), .a(a));
  Behind #(COUNT) behind_bit (.gate(vector[6]), .a(a));

  for (genvar i = 0; i < COUNT; i++) begin : cell_of
    always_latch if (scalar) y_scalar[i] = a;
    always_latch if (vector[6]) y_vector[i] = a;
    always_latch if (in_packed.gate) y_packed[i] = a;
    always_latch if (in_unpacked.gate) y_unpacked[i] = a;
    always_latch if (element[2]) y_element[i] = a;
    always_latch if (net) y_net[i] = a;
    always_latch if (wires.gate) y_interface[i] = a;
    always @(beside[3]) y_beside[i] = beside[3] & beside[5];
    always @(beside[3]) y_within[i] = Both();
    always @(scalar) if (scalar) shared[i] = 4'd9;
    always @(whole) y_whole[i] = whole[0] & enable;
  end

  // What another process, waiting on each target, makes of it.
  logic [3:0] shown[COUNT][9];
  logic [3:0] shown_shared[COUNT];
  logic shown_beside[COUNT], shown_within[COUNT], shown_whole[COUNT];
  for (genvar i = 0; i < COUNT; i++) begin : reader_of
    assign shown[i][0] = y_scalar[i];
    assign shown[i][1] = y_vector[i];
    assign shown[i][2] = y_packed[i];
    assign shown[i][3] = y_unpacked[i];
    assign shown[i][4] = y_element[i];
    assign shown[i][5] = y_net[i];
    assign shown[i][6] = y_interface[i];
    assign shown[i][7] = behind_scalar.y[i];
    assign shown[i][8] = behind_bit.y[i];
    assign shown_shared[i] = shared[i];
    assign shown_beside[i] = y_beside[i];
    assign shown_within[i] = y_within[i];
    assign shown_whole[i] = y_whole[i];
  end

  string places[9] = '{"scalar", "vector", "packed", "unpacked", "element",
                       "net", "interface", "port", "port of a bit"};

  task automatic Gates(logic to);
    scalar = to;
    vector[6] = to;
    in_packed.gate = to;
    in_unpacked.gate = to;
    element[2] = to;
    net_source = to;
    wires.gate = to;
    #1;
  endtask

  task automatic One(string name, int i, logic [3:0] got, expected);
    if (got !== expected)
      $fatal(1, "%s[%0d] of %0d was %b, expected %b", name, i, COUNT, got,
             expected);
  endtask

  task automatic Latched(logic [3:0] expected);
    for (int i = 0; i < COUNT; i++)
      foreach (places[place]) One(places[place], i, shown[i][place], expected);
  endtask

  task automatic Beside(logic expected);
    for (int i = 0; i < COUNT; i++) begin
      One("beside", i, 4'(shown_beside[i]), 4'(expected));
      One("within", i, 4'(shown_within[i]), 4'(expected));
    end
  endtask

  task automatic Run();
    a = 4'd2;
    vector = 8'd0;
    in_packed = '0;
    in_unpacked.pad = 0;
    beside = 8'd0;
    #1;
    Gates(1'b1);
    Latched(4'd2);
    repeat (8) begin
      Gates(1'b0);
      Gates(1'b1);
    end
    Gates(1'b0);
    a = 4'd7;
    #1;
    Latched(4'd2);
    // What lies beside the bit moves, and nothing follows it.
    vector[5:0] = 6'd21;
    in_packed.rest = 3'd3;
    in_unpacked.pad = 5;
    #1;
    Latched(4'd2);
    Gates(1'b1);
    Latched(4'd7);
    repeat (40) begin
      Gates(1'b0);
      Gates(1'b1);
    end
    a = 4'd12;
    #1;
    Latched(4'd12);

    repeat (8) begin
      beside[3] = 1'b1;
      #1;
      Beside(1'b0);
      beside[3] = 1'b0;
      #1;
      Beside(1'b0);
    end
    beside[5] = 1'b1;
    #1;
    Beside(1'b0);
    beside[3] = 1'b1;
    #1;
    Beside(1'b1);

    repeat (8) begin
      Gates(1'b0);
      Gates(1'b1);
    end
    foreach (shared[i]) shared[i] = 4'd1;
    #1;
    foreach (shared[i]) One("shared", i, shown_shared[i], 4'd1);
    Gates(1'b0);
    foreach (shared[i]) One("shared", i, shown_shared[i], 4'd1);
    Gates(1'b1);
    foreach (shared[i]) One("shared", i, shown_shared[i], 4'd9);

    whole = 2'b00;
    enable = 1'b0;
    #1;
    repeat (8) begin
      whole[0] = !whole[0];
      #1;
    end
    foreach (y_whole[i]) y_whole[i] = 1'b1;
    #1;
    foreach (y_whole[i]) One("whole", i, 4'(shown_whole[i]), 4'd1);
    whole[1] = 1'b1;
    #1;
    foreach (y_whole[i]) One("whole", i, 4'(shown_whole[i]), 4'd0);
  endtask
endmodule

module Top;
  Places #(.COUNT(1)) one ();
  Places #(.COUNT(3)) few ();
  Places #(.COUNT(40)) many ();

  initial begin
    fork
      one.Run();
      few.Run();
      many.Run();
    join
    $display("All checks passed");
  end
endmodule

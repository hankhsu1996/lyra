// A force on a net or a variable overrides its value until it is released (LRM
// 10.6.2), and only the forced name shows it: a port and what is connected to
// it are two objects a continuous assignment joins (LRM 23.3.3.2). A wait on
// some bits of a name is an event where the name's own bits change (LRM 9.4.2),
// so a procedure waiting on bits of the port counts what the port shows, and
// one waiting on the same bits of the connected variable what that holds:
// before the force, while it lasts, and once the port is released to what
// drives it. Each part is waited on by several procedures, one of them for an
// edge, and changes before the force, so none of this is the first change a
// wait is told of. A procedure that begins to wait on the bits later is told
// beside them. Each write is a step of its own.
module Leaf(input wire logic [99:0] net_port, input var logic [99:0] var_port);
  int net_bit = 0, net_rises = 0, net_slice = 0, net_late = 0;
  int var_bit = 0, var_rises = 0, var_slice = 0, var_late = 0;
  always @(net_port[3]) net_bit++;
  always @(posedge net_port[3]) net_rises++;
  always @(net_port[70:62]) net_slice++;
  always @(var_port[3]) var_bit++;
  always @(posedge var_port[3]) var_rises++;
  always @(var_port[70:62]) var_slice++;
  initial #15 forever @(net_port[3]) net_late++;
  initial #15 forever @(var_port[3]) var_late++;
endmodule

module Top;
  logic [99:0] v = '0;
  int v_bit = 0, v_rises = 0, v_slice = 0;
  always @(v[3]) v_bit++;
  always @(posedge v[3]) v_rises++;
  always @(v[70:62]) v_slice++;

  Leaf leaf(.net_port(v), .var_port(v));

  task automatic expect_counts(
      string when_, int port_bit, int port_rises, int port_slice, int port_late,
      int own_bit, int own_rises, int own_slice);
    if (leaf.net_bit !== port_bit || leaf.net_rises !== port_rises ||
        leaf.net_slice !== port_slice || leaf.net_late !== port_late)
      $fatal(1, "%s, the net port's waits counted %0d %0d %0d %0d, expected %0d %0d %0d %0d",
             when_, leaf.net_bit, leaf.net_rises, leaf.net_slice, leaf.net_late,
             port_bit, port_rises, port_slice, port_late);
    if (leaf.var_bit !== port_bit || leaf.var_rises !== port_rises ||
        leaf.var_slice !== port_slice || leaf.var_late !== port_late)
      $fatal(1, "%s, the variable port's waits counted %0d %0d %0d %0d, expected %0d %0d %0d %0d",
             when_, leaf.var_bit, leaf.var_rises, leaf.var_slice, leaf.var_late,
             port_bit, port_rises, port_slice, port_late);
    if (v_bit !== own_bit || v_rises !== own_rises || v_slice !== own_slice)
      $fatal(1, "%s, the variable's waits counted %0d %0d %0d, expected %0d %0d %0d",
             when_, v_bit, v_rises, v_slice, own_bit, own_rises, own_slice);
  endtask

  // Everything is zero at first, and what the start of the run counts is not
  // asked about.
  initial begin
    #5;
    leaf.net_bit = 0; leaf.net_rises = 0; leaf.net_slice = 0;
    leaf.var_bit = 0; leaf.var_rises = 0; leaf.var_slice = 0;
    v_bit = 0; v_rises = 0; v_slice = 0;

    #5 v[3] = 1'b1;
    #1 v[64] = 1'b1;
    #1 expect_counts("before the force", 1, 1, 1, 0, 1, 1, 1);

    #10 v[3] = 1'b0;
    #1 expect_counts("once more wait", 2, 1, 1, 1, 2, 1, 1);

    #1 force leaf.net_port = 100'b1000;
    force leaf.var_port = 100'b1000;
    #1 expect_counts("as the force begins", 3, 2, 2, 2, 2, 1, 1);
    // Only the variable moves while the port is forced.
    #1 v[3] = 1'b1;
    #1 v[3] = 1'b0;
    #1 v[70] = 1'b1;
    #1 expect_counts("under the force", 3, 2, 2, 2, 4, 2, 2);
    #1 force leaf.net_port = '0;
    force leaf.var_port = '0;
    #1 expect_counts("as it is forced again", 4, 2, 2, 3, 4, 2, 2);

    #1 release leaf.net_port;
    release leaf.var_port;
    #1 v[3] = 1'b1;
    #1 v[64] = 1'b0;
    #1 expect_counts("once released", 5, 3, 4, 4, 5, 3, 3);
    $display("All checks passed");
    $finish;
  end
endmodule

// An always_comb leaves out of its list "any expression that is also written
// within the block" (LRM 9.2.2.2.1), and the standard does not say whether a
// block that writes one bit of a variable has written the variable it reads.
// Lyra's choice: a read of all of a variable is left out only where one write
// is of all of it, and a read of some of the bits is left out bit by bit. All
// of it is the same read or write whether it is named by the variable or by a
// select of every bit or every element. So an update the block schedules for a
// part runs the block again where it reads the whole, and its result follows
// the variable, though the block writes every part of it one at a time; an
// update of the whole does not, and neither does one of a bit where some of
// the bits are read.
module Top;
  logic [3:0] in = '0;

  logic [3:0] by_name, by_select, by_pieces;
  logic [3:0] named = '0;
  always_comb begin
    named[0] <= in[0];
    by_name = named;
  end
  logic [3:0] selected = '0;
  always_comb begin
    selected[0] <= in[0];
    by_select = selected[3:0];
  end
  logic [3:0] pieces = '0;
  always_comb begin
    pieces[1:0] <= in[1:0];
    pieces[3:2] <= in[3:2];
    by_pieces = pieces[3:0];
  end

  int list[2] = '{default: 0};
  int by_slice;
  always_comb begin
    list[0] <= int'(in);
    by_slice = list[0:1].sum();
  end

  logic [3:0] all_selected = '0, all_named = '0;
  logic [3:0] of_all_selected, of_all_named;
  always_comb begin
    all_selected[3:0] <= in;
    of_all_selected = all_selected;
  end
  always_comb begin
    all_named <= in;
    of_all_named = all_named[3:0];
  end

  logic [3:0] partly = '0;
  logic [2:0] of_partly;
  always_comb begin
    partly[0] <= in[0];
    of_partly = partly[2:0];
  end

  task automatic expect_value(string name, int value, int expected);
    if (value !== expected)
      $fatal(1, "%s is %0d, expected %0d", name, value, expected);
  endtask

  initial begin
    #1 in = 4'b1111;
    #1;
    expect_value("by_name", int'(by_name), 1);
    expect_value("by_select", int'(by_select), 1);
    expect_value("by_pieces", int'(by_pieces), 15);
    expect_value("by_slice", by_slice, 15);
    expect_value("of_all_selected", int'(of_all_selected), 0);
    expect_value("of_all_named", int'(of_all_named), 0);
    expect_value("of_partly", int'(of_partly), 0);
    $display("All checks passed");
    $finish;
  end
endmodule

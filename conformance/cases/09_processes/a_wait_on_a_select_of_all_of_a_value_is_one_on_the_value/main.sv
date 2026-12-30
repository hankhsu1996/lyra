// A select that reaches every bit of a variable has the variable's value (LRM
// 11.5.1), so an event control on it is an event at each change of that value
// (LRM 9.4.2), and one on a select that leaves out any part is none where only
// that part changes. So it is for a packed value numbered either way, for one an
// enclosing select or a member reaches, for the elements of an array, for a
// variable a procedure declares, for what a modport expression names (LRM
// 25.5.4), and for a select whose place a genvar gives, which reaches all of
// its variable in one of the blocks and part of it in another. So it is too for
// a select that reaches past either end of what it selects from and covers it,
// whose bits out of range are always x (LRM 11.5.1). An edge is one of the
// least significant bit the select names (LRM 9.4.2), whatever changes above
// it, and there is none where that bit is out of range.
//
// Every wait stands before the first change, and each change is let settle
// before the next.
interface Bus;
  logic [7:0] data = '0;
  logic [3:0] tag = '0;
  modport seen(input .all_data(data[7:0]), input .low_data(data[6:0]),
               input .joined({data, tag}));
endinterface

module Watcher (
    Bus.seen bus
);
  int all_data = 0, low_data = 0, all_joined = 0, low_joined = 0;
  always @(bus.all_data) all_data++;
  always @(bus.low_data) low_data++;
  always @(bus.joined[11:0]) all_joined++;
  always @(bus.joined[10:0]) low_joined++;
endmodule

module Top;
  logic [31:0] down = '0;
  logic [0:31] up = '0;
  logic [3:0][7:0] rows = '0;
  int down_all = 0, down_low = 0, down_high = 0, down_past = 0, down_by_width = 0;
  int up_all = 0, up_low = 0, rows_all = 0, rows_three = 0, row_all = 0;
  always @(down[31:0]) down_all++;
  always @(down[30:0]) down_low++;
  always @(down[31:1]) down_high++;
  always @(down[0+:40]) down_past++;
  always @(down[31-:32]) down_by_width++;
  always @(up[0:31]) up_all++;
  always @(up[1:31]) up_low++;
  always @(rows[3:0]) rows_all++;
  always @(rows[2:0]) rows_three++;
  always @(rows[3][7:0]) row_all++;

  int rises = 0, falls = 0, down_below = 0, edges_below = 0;
  always @(posedge down[31:0]) rises++;
  always @(negedge down[31:0]) falls++;
  always @(down[-4+:40]) down_below++;
  always @(edge down[-4+:40]) edges_below++;

  struct {
    logic [15:0] word;
    logic [7:0] rest;
  } held = '{default: '0};
  typedef struct packed {logic [7:0] only;} one_member_t;
  one_member_t single = '0;
  int member_all = 0, member_low = 0, single_all = 0;
  always @(held.word[15:0]) member_all++;
  always @(held.word[14:0]) member_low++;
  always @(single.only) single_all++;

  int list[0:3] = '{default: 0};
  int sum_all, sum_three;
  always_comb sum_all = list[0:3].sum();
  always_comb sum_three = list[0:2].sum();
  logic [7:0] elements[1:0] = '{default: '0};
  int element_all = 0;
  always @(elements[1][7:0]) element_all++;

  // Covers the variable in the first block, and leaves its lowest bits out in
  // the others.
  logic [7:0] placed[3] = '{default: '0};
  int placed_changes[3] = '{default: 0};
  for (genvar i = 0; i < 3; i++) begin : place
    logic [7:0] here;
    assign here = placed[i];
    always @(here[i+:8]) placed_changes[i]++;
  end

  wire [7:0] net_all;
  logic [7:0] driver = '0;
  assign net_all[7:0] = driver;
  int net_changes = 0;
  always @(net_all[7:0]) net_changes++;

  Bus bus ();
  Watcher watcher (bus);

  task automatic follow(ref logic [31:0] given, output int changes);
    changes = 0;
    fork
      repeat (2) begin
        @(given[31:0]);
        changes++;
      end
    join
  endtask

  task automatic expect_count(string name, int counted, int expected);
    if (counted !== expected)
      $fatal(1, "%s was %0d, expected %0d", name, counted, expected);
  endtask

  initial begin
    automatic logic [7:0] own = '0;
    automatic int own_changes = 0;
    int given_changes;
    #1;
    {down_all, down_low, down_high, down_past, down_by_width} = '0;
    {up_all, up_low, rows_all, rows_three, row_all} = '0;
    {rises, falls, member_all, member_low, single_all} = '0;
    {element_all, net_changes, down_below, edges_below} = '0;
    placed_changes = '{default: 0};

    down[31] = 1'b1;
    #1 down[0] = 1'b1;
    #1 down[31:0] = 32'h0000_0002;
    #1 down[31:0] = down;
    #1 expect_count("down_all", down_all, 3);
    expect_count("down_low", down_low, 2);
    expect_count("down_high", down_high, 2);
    expect_count("down_past", down_past, 3);
    expect_count("down_by_width", down_by_width, 3);
    expect_count("rises", rises, 1);
    expect_count("falls", falls, 1);
    expect_count("down_below", down_below, 3);
    expect_count("edges_below", edges_below, 0);

    up[0] = 1'b1;
    #1 up[31] = 1'b1;
    #1 expect_count("up_all", up_all, 2);
    expect_count("up_low", up_low, 1);

    rows[3] = 8'h80;
    #1 rows[0] = 8'h01;
    #1 expect_count("rows_all", rows_all, 2);
    expect_count("rows_three", rows_three, 1);
    expect_count("row_all", row_all, 1);

    held.word[15] = 1'b1;
    #1 held.word[0] = 1'b1;
    #1 held.rest = 8'h01;
    #1 single = 8'h80;
    #1 expect_count("member_all", member_all, 2);
    expect_count("member_low", member_low, 1);
    expect_count("single_all", single_all, 1);

    list[3] = 5;
    #1 expect_count("sum_all", sum_all, 5);
    expect_count("sum_three", sum_three, 0);
    list[0:3] = '{1, 2, 3, 4};
    #1 expect_count("sum_all", sum_all, 10);
    expect_count("sum_three", sum_three, 6);
    elements[0] = 8'h01;
    #1 elements[1][7] = 1'b1;
    #1 expect_count("element_all", element_all, 1);

    placed = '{default: 8'h80};
    #1 placed = '{default: 8'h81};
    #1 placed = '{default: 8'h83};
    #1 expect_count("placed_changes[0]", placed_changes[0], 3);
    expect_count("placed_changes[1]", placed_changes[1], 2);
    expect_count("placed_changes[2]", placed_changes[2], 1);

    driver = 8'h80;
    #1 driver = 8'h81;
    #1 expect_count("net_changes", net_changes, 2);

    bus.data[7] = 1'b1;
    #1 bus.data[0] = 1'b1;
    #1 bus.tag = 4'h1;
    #1 expect_count("all_data", watcher.all_data, 2);
    expect_count("low_data", watcher.low_data, 1);
    expect_count("all_joined", watcher.all_joined, 3);
    expect_count("low_joined", watcher.low_joined, 2);

    fork
      repeat (2) begin
        @(own[7:0]);
        own_changes++;
      end
      begin
        #1 own[7] = 1'b1;
        #1 own[0] = 1'b1;
      end
    join
    expect_count("own_changes", own_changes, 2);

    fork
      follow(down, given_changes);
      begin
        #1 down[31] = 1'b1;
        #1 down[0] = 1'b1;
      end
    join
    expect_count("given_changes", given_changes, 2);

    $display("All checks passed");
    $finish;
  end
endmodule

// The sampled value of a variable in a time slot is its value when the slot
// began (LRM 16.5.1), whichever parts of it the slot writes and in whatever
// order, and whether or not a process waits for it to change (LRM 9.4.2).
//
// Every variable but the object and the net stands twice: nothing waits for the
// quiet one, and the heard one has a process waiting for the whole of it, for
// an edge of a bit of it, or for one part of it. One procedure writes both at
// each positive edge, part by part, and copies them at the negative edge, where
// nothing writes. It reads the sampled values of what it writes by blocking
// assignment only at every third edge, so between two reads the variables have
// changed in slots that read nothing. Nothing else writes them, so every check
// holds whatever order the procedures run in.
module Top;
  typedef struct {
    int count;
    int list[6];
    logic [149:0] wide;
  } record_t;

  // An object keeps the sampled value of a property for a method that reads it.
  class Holder;
    int list[5];
    int spare;
    function automatic int list_began(int at);
      return $sampled(list[at]);
    endfunction
  endclass

  logic clk = 0;
  int edges = 0;
  int reads = 0;
  int wakes = 0;
  int updates = 0;

  record_t quiet_record, heard_record, record_began;
  int quiet_grid[4][5], heard_grid[4][5], grid_began[4][5];
  logic [149:0] quiet_wide = '0, heard_wide = '0, wide_began = '0;
  int quiet_dynamic[], heard_dynamic[], dynamic_began[];
  int quiet_queue[$], heard_queue[$], queue_began[$];
  int quiet_later[4], heard_later[4], later_began[4];
  Holder holder = new;
  int holder_began[5];

  logic [149:0] drives_net = '0;
  wire [149:0] net_shown = drives_net;
  logic [149:0] net_began = '0;

  always #5 clk = ~clk;

  always @(posedge heard_record.wide[70]) wakes = wakes + 1;
  always @(heard_record.list[2]) wakes = wakes + 1;
  always @(heard_grid[1][3]) wakes = wakes + 1;
  always @(heard_wide) wakes = wakes + 1;
  always @(heard_dynamic[1]) wakes = wakes + 1;
  always @(heard_queue[1]) wakes = wakes + 1;
  int sum;
  always_comb sum = heard_grid[2][0] + heard_grid[2][1];

  // An update lands after the procedure that scheduled it (LRM 10.4.2), so
  // what it changed is read by a process it wakes.
  always @(heard_later[3]) begin
    updates = updates + 1;
    if ($sampled(heard_later) != later_began) $fatal(1, "the updated variable a process waits for");
    if ($sampled(quiet_later) != later_began) $fatal(1, "the updated variable nothing waits for");
  end
  // The slot the net first shows its driver in samples the default of its type
  // (LRM 16.5.1), which is not the subject here.
  always @(net_shown) if ($time > 0) begin
    updates = updates + 1;
    if ($sampled(net_shown) !== net_began) $fatal(1, "the net");
  end

  function automatic void put(ref int place, input int value);
    place = value;
  endfunction

  function automatic void check_began(string moment);
    if (edges % 3 != 0) return;
    reads = reads + 1;
    if ($sampled(quiet_record) !== record_began) $fatal(1, "%s: the quiet record", moment);
    if ($sampled(heard_record) !== record_began) $fatal(1, "%s: the heard record", moment);
    if ($sampled(quiet_grid) != grid_began) $fatal(1, "%s: the quiet grid", moment);
    if ($sampled(heard_grid) != grid_began) $fatal(1, "%s: the heard grid", moment);
    if ($sampled(quiet_wide) !== wide_began) $fatal(1, "%s: the quiet vector", moment);
    if ($sampled(heard_wide) !== wide_began) $fatal(1, "%s: the heard vector", moment);
    if ($sampled(quiet_dynamic) != dynamic_began) $fatal(1, "%s: the quiet array", moment);
    if ($sampled(heard_dynamic) != dynamic_began) $fatal(1, "%s: the heard array", moment);
    if ($sampled(quiet_queue) != queue_began) $fatal(1, "%s: the quiet queue", moment);
    if ($sampled(heard_queue) != queue_began) $fatal(1, "%s: the heard queue", moment);
    for (int i = 0; i < 4; i++) begin
      int at = (i * 3) % 4;
      if ($sampled(quiet_grid[at][i]) != grid_began[at][i]) $fatal(1, "%s: a quiet element", moment);
      if ($sampled(heard_grid[at][i]) != grid_began[at][i]) $fatal(1, "%s: a heard element", moment);
    end
    for (int i = 0; i < 5; i++) begin
      if (holder.list_began(i) != holder_began[i]) $fatal(1, "%s: the property", moment);
    end
  endfunction

  // At every other edge only bits of the record are written.
  function automatic void write_records(int seed);
    if (seed % 2 == 0) begin
      quiet_record.count = seed;
      heard_record.count = seed;
      for (int i = 0; i < 6; i++) begin
        quiet_record.list[(i*5+seed)%6] = seed + i;
        heard_record.list[(i*5+seed)%6] = seed + i;
      end
    end
    // Bits that meet, bits inside those, and bits far from both.
    quiet_record.wide[60+:8] = seed[7:0];
    heard_record.wide[60+:8] = seed[7:0];
    quiet_record.wide[68+:8] = ~seed[7:0];
    heard_record.wide[68+:8] = ~seed[7:0];
    quiet_record.wide[64+:2] = seed[1:0];
    heard_record.wide[64+:2] = seed[1:0];
    quiet_record.wide[149] = seed[0];
    heard_record.wide[149] = seed[0];
  endfunction

  function automatic void write_grids(int seed);
    // One row in order, one from its end, one through a reference, and one
    // whole.
    for (int i = 0; i < 5; i++) begin
      quiet_grid[1][i] = seed * i;
      heard_grid[1][i] = seed * i;
      quiet_grid[2][4-i] = seed - i;
      heard_grid[2][4-i] = seed - i;
    end
    put(quiet_grid[3][seed%5], seed + 7);
    put(heard_grid[3][seed%5], seed + 7);
    quiet_grid[0] = '{default: seed};
    heard_grid[0] = '{default: seed};
    quiet_grid[1][2] = -seed;
    heard_grid[1][2] = -seed;
  endfunction

  function automatic void write_vectors(int seed);
    // The whole first, at some edges, and then parts of it.
    if (seed % 6 == 3) begin
      quiet_wide = {5{30'(seed * 12345)}};
      heard_wide = {5{30'(seed * 12345)}};
    end
    quiet_wide[seed%150] = ~quiet_wide[seed%150];
    heard_wide[seed%150] = ~heard_wide[seed%150];
    quiet_wide[(seed*37)%140+:9] = seed[8:0];
    heard_wide[(seed*37)%140+:9] = seed[8:0];
  endfunction

  function automatic void write_containers(int seed);
    if (seed % 6 == 3) begin
      quiet_queue = '{seed, seed + 1, seed + 2};
      heard_queue = '{seed, seed + 1, seed + 2};
    end
    if (seed % 4 == 1) begin
      quiet_dynamic = new[seed % 7 + 3] (quiet_dynamic);
      heard_dynamic = new[seed % 7 + 3] (heard_dynamic);
      quiet_queue.push_front(seed);
      heard_queue.push_front(seed);
    end
    for (int i = 0; i < quiet_dynamic.size(); i++) begin
      quiet_dynamic[i] = seed + i;
      heard_dynamic[i] = seed + i;
    end
    if (seed % 4 == 3) begin
      quiet_queue.push_back(seed);
      heard_queue.push_back(seed);
    end
    for (int i = quiet_queue.size() - 1; i >= 0; i--) begin
      quiet_queue[i] = seed - i;
      heard_queue[i] = seed - i;
    end
  endfunction

  always @(posedge clk) begin
    edges = edges + 1;
    check_began("before any write");
    write_records(edges);
    write_grids(edges);
    check_began("among the writes");
    write_vectors(edges);
    write_containers(edges);
    holder.list[edges%5] = edges;
    put(holder.list[(edges+2)%5], edges + 50);
    check_began("after the writes");
    write_grids(edges + 100);
    write_vectors(edges + 100);
    write_records(edges + 100);
    check_began("after a second write of each");
    quiet_later[edges%4] <= edges;
    heard_later[edges%4] <= edges;
    quiet_later[3] <= edges + 1;
    heard_later[3] <= edges + 1;
    drives_net[edges%150] = ~drives_net[edges%150];
  end

  always @(negedge clk) begin
    record_began = quiet_record;
    grid_began = quiet_grid;
    wide_began = quiet_wide;
    dynamic_began = quiet_dynamic;
    queue_began = quiet_queue;
    later_began = quiet_later;
    net_began = net_shown;
    holder_began = holder.list;
  end

  initial begin
    #405;
    $finish;
  end

  final begin
    if (reads < 40) $fatal(1, "the sampled values were read %0d times", reads);
    if (updates < 70) $fatal(1, "the updates were read %0d times", updates);
    if (wakes == 0) $fatal(1, "no process waiting for a part ran");
    $display("All checks passed");
  end
endmodule

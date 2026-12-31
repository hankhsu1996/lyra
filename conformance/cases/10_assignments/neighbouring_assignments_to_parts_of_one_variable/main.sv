// Assignments standing next to each other that write parts of one variable
// write it in the order they stand (LRM 9.3.1, 10.4.1), and so do nonblocking
// ones when their updates are performed (LRM 10.4.2). Each changes the bits it
// names and leaves the rest (LRM 11.5.1), a later one reads what an earlier
// one wrote, and each that changes the variable is an update event of its own
// (LRM 4.3). So a covergroup sampled as the variable changes samples between
// two of them (LRM 19.3), and a wait for an expression sees it change though
// the last of them restores what the expression was (LRM 9.4.2). A concatenation
// that is driven gives each of its parts the bits standing for it (LRM 10.3.2,
// 11.4.12).
//
// The same writes are made in modules differing only in what waits on the
// variables, since what a variable holds afterwards depends on none of it.
module Written #(
    parameter int WAITS = 0
) (
    input logic clk
);
  typedef struct packed {
    logic valid;
    logic [6:0] id;
    logic [7:0] data;
  } small_t;
  typedef struct packed {
    logic [40:0] high;
    logic [39:0] over_a_word;
    bit [46:0] two_state;
    logic [299:0] wide;
    logic [3:0] low;
  } vast_t;
  typedef struct {
    int count;
    small_t held;
  } boxed_t;

  boxed_t boxed[2];
  small_t gathered;
  small_t blocking;
  small_t scheduled;
  small_t gapped;
  small_t table_of[4];
  small_t copied;
  vast_t vast;
  vast_t vast_scheduled;
  logic [255:0] far_apart;
  bit [15:0] two_state;
  logic [15:0] overlapping;
  logic [15:0] chained;
  logic [31:0] chosen;
  logic [15:0] settled;
  small_t from;
  int at;
  integer nowhere = 'x;
  int calls;

  int woken[12];
  if (WAITS == 1) begin : on_the_whole
    always @(blocking) woken[0]++;
    always @(scheduled) woken[1]++;
    always @(gapped) woken[2]++;
    always @(table_of[1]) woken[3]++;
    always @(vast) woken[4]++;
    always @(vast_scheduled) woken[5]++;
    always @(far_apart) woken[6]++;
    always @(two_state) woken[7]++;
    always @(overlapping) woken[8]++;
    always @(chained) woken[9]++;
    always @(chosen) woken[10]++;
    always @(settled) woken[11]++;
  end else if (WAITS == 2) begin : on_a_part
    always @(blocking.id) woken[0]++;
    always @(scheduled.valid) woken[1]++;
    always @(gapped.data[1:0]) woken[2]++;
    always @(table_of[1].data) woken[3]++;
    always @(vast.over_a_word) woken[4]++;
    always @(vast_scheduled.wide[299:296]) woken[5]++;
    always @(far_apart[255]) woken[6]++;
    always @(two_state[2]) woken[7]++;
    always @(overlapping[7:4]) woken[8]++;
    always @(chained[15:8]) woken[9]++;
    always @(chosen[15:8]) woken[10]++;
    always @(settled[15:8]) woken[11]++;
  end else if (WAITS == 3) begin : combinational
    small_t of_blocking, of_scheduled, of_element;
    vast_t of_vast, of_vast_scheduled;
    logic [255:0] of_far_apart;
    logic [15:0] of_overlapping, of_settled;
    assign of_blocking = blocking;
    assign of_scheduled = {scheduled.data, scheduled.id, scheduled.valid};
    always_comb of_element = table_of[1];
    assign of_vast = vast;
    always_comb of_vast_scheduled = vast_scheduled;
    assign of_far_apart = far_apart;
    assign of_overlapping = ~overlapping;
    assign of_settled = settled;
  end else if (WAITS == 4) begin : on_an_edge
    always @(posedge blocking.valid) woken[0]++;
    always @(negedge scheduled.data[0]) woken[1]++;
    always @(posedge gapped.data[0]) woken[2]++;
    always @(posedge table_of[1].valid) woken[3]++;
    always @(posedge vast.low[0]) woken[4]++;
    always @(posedge vast_scheduled.low[0]) woken[5]++;
    always @(posedge far_apart[0]) woken[6]++;
    always @(posedge two_state[0]) woken[7]++;
    always @(posedge overlapping[0]) woken[8]++;
    always @(posedge chained[0]) woken[9]++;
    always @(posedge chosen[0]) woken[10]++;
    always @(posedge settled[1]) woken[11]++;
  end else if (WAITS == 5) begin : sampled
    int differed = 0;
    always @(posedge clk)
      if ($sampled(blocking) !== blocking ||
          $sampled(scheduled) !== scheduled ||
          $sampled(vast.wide) !== vast.wide)
        differed++;
  end

  // One assignment drives the parts either side of what another drives.
  logic [15:0] driven;
  logic [11:0] outer;
  logic [3:0] inner;
  assign {driven[15:8], driven[3:0]} = outer;
  assign driven[7:4] = inner;

  always_comb begin
    settled[3:0] = from.id[3:0];
    settled[7:4] = from.valid ? from.data[3:0] : 4'h6;
    settled[15:8] = from.data ^ 8'hff;
  end

  // Reads and writes something else, so it runs once where it stands.
  function automatic logic [7:0] counted(logic [7:0] seen);
    calls++;
    return seen + calls[7:0];
  endfunction

  // `named` is another name of the variable the task also names itself.
  task automatic through_two_names(ref small_t named);
    named.id = 7'h11;
    named.data = {1'b0, copied.id};
    if (copied !== 16'h1111)
      $fatal(1, "a value read by the first name gave %h", copied);
    copied.id = 7'h22;
    copied.data = {1'b0, named.id};
  endtask

  task automatic of_a_local(output small_t made);
    small_t mine = '1;
    mine.valid = 0;
    mine.id = 7'h2a;
    mine.data = {mine.valid, mine.id};
    made = mine;
  endtask

  task clear;
    from = '0;
    blocking = '0;
    scheduled = 16'h0001;
    gapped = 16'h55aa;
    table_of = '{default: 16'h0000};
    vast = '0;
    vast_scheduled = '0;
    far_apart = '0;
    two_state = '1;
    overlapping = '0;
    chained = 16'h0102;
    chosen = '0;
    gathered = '0;
    foreach (boxed[i]) boxed[i] = '{count: 0, held: '0};
    calls = 0;
    #1;
    foreach (woken[i]) woken[i] = 0;
  endtask

  task run;
    small_t made;
    clear();

    from = 16'h8000 | 16'h2b00 | 16'h00c4;
    blocking.valid = from.valid;
    blocking.id = from.id;
    blocking.data = from.data;
    if (blocking !== 16'habc4)
      $fatal(1, "fields written at once gave %h", blocking);

    scheduled.data <= from.data;
    scheduled.valid <= from.valid;
    scheduled.id <= from.id;
    from = 16'h7e3c;
    if (scheduled !== 16'h0001)
      $fatal(1, "an update was performed early: %h", scheduled);
    #1;
    if (scheduled !== 16'habc4)
      $fatal(1, "scheduled fields gave %h", scheduled);
    if (settled !== {8'hc3, 4'h6, 4'he})
      $fatal(1, "fields written by an always_comb gave %h", settled);

    // The bits no assignment names keep what they held.
    gapped.valid = 1'b1;
    gapped.data[1:0] = 2'b01;
    gapped.data[7:6] = 2'bzx;
    #1;
    if (gapped !== {8'hd5, 8'bzx101001})
      $fatal(1, "fields with gaps between them gave %b", gapped);

    // One element, chosen by a variable, and one no index names.
    at = 1;
    table_of[at].valid = 1'b1;
    table_of[at].id = 7'h01;
    table_of[at].data = 8'h42;
    table_of[at+1].data <= 8'h99;
    table_of[at+1].valid <= 1'b1;
    table_of[nowhere].id = 7'h7f;
    table_of[nowhere].data = 8'hff;
    table_of[at+3].valid <= 1'b1;
    table_of[at+3].data <= 8'hff;
    at = 0;
    #1;
    if (table_of[0] !== 16'h0000 || table_of[1] !== 16'h8142 ||
        table_of[2] !== 16'h8099 || table_of[3] !== 16'h0000)
      $fatal(1, "elements hold %p", table_of);

    // Values read from elements of another variable, and a member of an
    // unpacked structure written by its fields.
    gathered.valid = table_of[at+2].valid;
    gathered.id = table_of[at+1].id;
    gathered.data = table_of[at+2].data;
    boxed[at+1].held.id = 7'h2b;
    boxed[at+1].held.data = gathered.data;
    boxed[at+1].held.valid = gathered.valid;
    boxed[at+1].count = 5;
    #1;
    if (gathered !== 16'h8199)
      $fatal(1, "fields read from other elements gave %h", gathered);
    if (boxed[1].held !== 16'hab99 || boxed[1].count != 5 ||
        boxed[0].held !== 16'h0000 || boxed[0].count != 0)
      $fatal(1, "a member written by its fields gave %p", boxed);

    // Each field is worked out from what the same variable holds.
    gathered.id++;
    gathered.data = gathered.data - 8'h01;
    gathered.valid = !gathered.valid;
    table_of[at+2].id++;
    table_of[at+2].data += {7'h00, table_of[at+2].valid};
    #1;
    if (gathered !== 16'h0298 || table_of[2] !== 16'h819a)
      $fatal(1, "fields worked out from themselves gave %h and %h", gathered,
             table_of[2]);

    // The first write moves the element the second is reached through.
    table_of[0] = 16'h0000;
    table_of[1] = 16'h0000;
    table_of[table_of[0].id[1:0]].id = 7'h01;
    table_of[table_of[0].id[1:0]].data = 8'h77;
    #1;
    if (table_of[0] !== 16'h0100 || table_of[1] !== 16'h0077)
      $fatal(1, "an index the writes change chose %p", table_of);

    vast.high = 41'h1ff_0000_0001;
    vast.over_a_word = 40'hab_cdef_0123;
    vast.two_state = 47'h7fff_0000_ffff;
    vast.wide = {4'hf, 292'h5, 4'bx01z};
    vast.low = 4'h9;
    vast_scheduled.low <= 4'h9;
    vast_scheduled.wide <= {4'hf, 292'h5, 4'bx01z};
    vast_scheduled.two_state <= 47'h7fff_0000_ffff;
    vast_scheduled.over_a_word <= 40'hab_cdef_0123;
    vast_scheduled.high <= 41'h1ff_0000_0001;
    #1;
    if (vast !== {41'h1ff_0000_0001, 40'hab_cdef_0123, 47'h7fff_0000_ffff,
                   4'hf, 292'h5, 4'bx01z, 4'h9})
      $fatal(1, "fields over several words gave %h", vast);
    if (vast_scheduled !== vast)
      $fatal(1, "the same fields scheduled gave %h", vast_scheduled);

    far_apart[0] = 1'b1;
    far_apart[255] = 1'b1;
    far_apart[127:120] = 8'h3c;
    #1;
    if (far_apart !== {1'b1, 127'h0, 8'h3c, 119'h0, 1'b1})
      $fatal(1, "parts far apart gave %h", far_apart);

    // A 2-state variable holds 0 where the value written has an x or a z.
    two_state[3:0] = 4'b1x0z;
    two_state[7:4] = 4'b0101;
    two_state[15:12] = 4'bzzzz;
    #1;
    if (two_state !== 16'h0f58)
      $fatal(1, "a 2-state variable gave %h", two_state);

    // The later of two that name one bit is the one it keeps.
    overlapping[11:0] = 12'habd;
    overlapping[7:4] = 4'h1;
    overlapping[15:6] = 10'h3f0;
    #1;
    if (overlapping !== 16'hfc1d)
      $fatal(1, "parts over one another gave %h", overlapping);

    // Each value is read once what stands before it was written.
    chained[7:0] = chained[15:8];
    chained[15:8] = chained[7:0] + 8'h10;
    #1;
    if (chained !== 16'h1101)
      $fatal(1, "a value reading the last write gave %h", chained);
    chained[7:0] <= chained[15:8];
    chained[15:8] <= chained[7:0];
    #1;
    if (chained !== 16'h0111) $fatal(1, "two halves swapped gave %h", chained);

    chosen[7:0] = counted(8'h10);
    chosen[15:8] = counted(8'h20);
    chosen[23:16] = calls == 2 ? counted(8'h30) : 8'h00;
    chosen[31:24] = calls[7:0];
    #1;
    if (chosen !== 32'h0333_2211 || calls != 3)
      $fatal(1, "values that are calls gave %h", chosen);

    copied = '0;
    through_two_names(copied);
    if (copied !== 16'h2222)
      $fatal(1, "a value read by another name gave %h", copied);
    of_a_local(made);
    if (made !== 16'h2a2a) $fatal(1, "a local's fields gave %h", made);

    // An override holds the variable until it ends (LRM 10.6).
    force blocking = 16'h1234;
    blocking.valid = 1'b1;
    blocking.id = 7'h7f;
    #1;
    if (blocking !== 16'h1234)
      $fatal(1, "a forced variable was written: %h", blocking);
    release blocking;
    blocking.id = 7'h01;
    blocking.data = 8'h02;
    #1;
    if (blocking !== 16'h0102)
      $fatal(1, "a released variable holds %h", blocking);
    assign blocking = 16'h4321;
    blocking.id = 7'h01;
    blocking.data = 8'h02;
    #1;
    if (blocking !== 16'h4321)
      $fatal(1, "an assigned variable was written: %h", blocking);
    deassign blocking;
    blocking.id <= 7'h05;
    blocking.data <= 8'h06;
    #1;
    if (blocking !== 16'h0506)
      $fatal(1, "a deassigned variable holds %h", blocking);

    // What drives a variable goes on beneath a force, and shows once the force
    // is released (LRM 10.6.2).
    outer = 12'h123;
    inner = 4'h4;
    #1;
    if (driven !== 16'h1243)
      $fatal(1, "a variable driven in parts holds %h", driven);
    force driven = 16'hffff;
    #1;
    outer = 12'h567;
    #1;
    if (driven !== 16'hffff)
      $fatal(1, "a driver showed through a force: %h", driven);
    release driven;
    #1;
    if (driven !== 16'h5647)
      $fatal(1, "a variable driven again holds %h", driven);
  endtask
endmodule

// What tells one update of a variable from the next.
module Between;
  typedef struct packed {
    logic [3:0] a;
    logic [3:0] b;
  } pair_t;

  pair_t sampled, sampled_scheduled;
  pair_t summed, summed_scheduled;
  pair_t odd, odd_scheduled;
  int sums = 0, sums_scheduled = 0;
  int edges = 0, edges_scheduled = 0;
  logic [3:0] restored, restored_scheduled;
  int changes = 0, changes_scheduled = 0;

  covergroup of_blocking @(sampled);
    option.per_instance = 1;
    coverpoint sampled {bins between = {8'h30}; bins after = {8'h35};}
  endgroup
  covergroup of_scheduled @(sampled_scheduled);
    option.per_instance = 1;
    coverpoint sampled_scheduled {bins between = {8'h30}; bins after = {8'h35};}
  endgroup
  of_blocking blocking;
  of_scheduled scheduled;

  always @(summed.a + summed.b) sums++;
  always @(summed_scheduled.a + summed_scheduled.b) sums_scheduled++;
  always @(posedge ^odd) edges++;
  always @(posedge ^odd_scheduled) edges_scheduled++;
  always @(restored) changes++;
  always @(restored_scheduled) changes_scheduled++;

  task run;
    sampled = '0;
    sampled_scheduled = '0;
    summed = 8'h01;
    summed_scheduled = 8'h01;
    odd = 8'h01;
    odd_scheduled = 8'h01;
    restored = '0;
    restored_scheduled = '0;
    #1;
    blocking = new;
    scheduled = new;
    sums = 0;
    sums_scheduled = 0;
    edges = 0;
    edges_scheduled = 0;
    changes = 0;
    changes_scheduled = 0;
    #1;
    sampled.a = 4'h3;
    sampled.b = 4'h5;
    sampled_scheduled.a <= 4'h3;
    sampled_scheduled.b <= 4'h5;
    summed.a = 4'h1;
    summed.b = 4'h0;
    summed_scheduled.a <= 4'h1;
    summed_scheduled.b <= 4'h0;
    odd.a = 4'h1;
    odd.b = 4'h0;
    odd_scheduled.a <= 4'h1;
    odd_scheduled.b <= 4'h0;
    restored[1:0] = 2'b01;
    restored[0] = 1'b0;
    restored_scheduled[1:0] <= 2'b01;
    restored_scheduled[0] <= 1'b0;
    #1;
    if (blocking.get_inst_coverage() != 100.0)
      $fatal(1, "a covergroup missed a value: %f",
             blocking.get_inst_coverage());
    if (scheduled.get_inst_coverage() != 100.0)
      $fatal(1, "a covergroup missed an update's value: %f",
             scheduled.get_inst_coverage());
    if (sums == 0 || sums_scheduled == 0)
      $fatal(1, "a sum changed and changed back unseen: %0d %0d", sums,
             sums_scheduled);
    if (edges == 0 || edges_scheduled == 0)
      $fatal(1, "a parity rose unseen: %0d %0d", edges, edges_scheduled);
    if (changes == 0 || changes_scheduled == 0)
      $fatal(1, "a bit changed and changed back unseen: %0d %0d", changes,
             changes_scheduled);
  endtask
endmodule

module Top;
  logic clk = 0;
  Written #(.WAITS(0)) quiet (clk);
  Written #(.WAITS(1)) whole (clk);
  Written #(.WAITS(2)) part (clk);
  Written #(.WAITS(3)) read (clk);
  Written #(.WAITS(4)) edged (clk);
  Written #(.WAITS(5)) sampled (clk);
  Between between ();

  initial begin
    quiet.run();
    whole.run();
    part.run();
    foreach (whole.woken[i])
      if (whole.woken[i] == 0 || part.woken[i] == 0)
        $fatal(1, "wait %0d saw no change: %0d %0d", i, whole.woken[i],
               part.woken[i]);
    read.run();
    if (read.combinational.of_blocking !== 16'h0506 ||
        read.combinational.of_scheduled !== {8'hc4, 7'h2b, 1'b1} ||
        read.combinational.of_element !== 16'h0077 ||
        read.combinational.of_vast !== read.vast ||
        read.combinational.of_vast_scheduled !== read.vast ||
        read.combinational.of_far_apart !== read.far_apart ||
        read.combinational.of_overlapping !== 16'h03e2 ||
        read.combinational.of_settled !== {8'hc3, 4'h6, 4'he})
      $fatal(1, "a reader of what was written holds something else");
    edged.run();
    foreach (edged.woken[i])
      if (i != 7 && edged.woken[i] == 0)
        $fatal(1, "edge %0d was not seen", i);
    if (edged.woken[2] != 1 || edged.woken[7] != 0)
      $fatal(1, "edges of bits written once were seen %0d and %0d times",
             edged.woken[2], edged.woken[7]);

    // A sampled value is the one from before anything the time step wrote
    // (LRM 16.5.1).
    sampled.run();
    #1;
    clk = 1;
    #1;
    if (sampled.sampled.differed != 0)
      $fatal(1, "a sampled value differed though nothing was written");
    clk = 0;
    #1;
    sampled.blocking.id = 7'h33;
    sampled.blocking.data = 8'h44;
    clk = 1;
    #1;
    if (sampled.sampled.differed != 1)
      $fatal(1, "a sampled value showed what its time step wrote");

    between.run();
    $display("All checks passed");
    $finish;
  end
endmodule

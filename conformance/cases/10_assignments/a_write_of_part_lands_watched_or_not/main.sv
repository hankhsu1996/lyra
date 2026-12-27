// Writing part of a variable -- an element, a member, some bits, or a part of
// one of those -- changes that part and leaves the rest (LRM 7.2, 7.4, 11.5.1),
// whether or not a process waits on the variable. A position the variable does
// not have, or one with an unknown bit, writes nothing (LRM 7.4.5), and bits
// partly outside a value write the positions inside it (LRM 11.5.1). So one
// module's variables, written the same way beside waits and with none, hold
// the same values, and each wait sees its variable change (LRM 9.4.2).
interface Bus;
  logic [15:0] lanes[2];
endinterface

module Written #(parameter bit WAITED_ON = 0) ();
  typedef struct packed {
    logic valid;
    logic [6:0] id;
    logic [63:0] data;
    logic [31:0] tail;
  } entry_t;
  typedef struct {
    int number;
    string name;
    entry_t entries[3];
  } record_t;
  typedef union tagged {
    logic [31:0] word;
    struct packed {logic [7:0] hi; logic [7:0] lo;} pair;
  } choice_t;

  class Holder;
    entry_t entries[2];
    int count;
  endclass

  logic [7:0] narrow = 8'h00;
  entry_t grid[4][2];
  record_t plain;
  choice_t choice = tagged pair 16'hffff;
  logic [2999:0] vast;
  entry_t resized[];
  logic [15:0] held = 16'h1234;
  Bus bus ();
  virtual Bus through = bus;
  Holder holder;

  int at, bit_at;
  integer nowhere = 'x;
  int woken[8];

  if (WAITED_ON) begin : waits
    always @(narrow) woken[0]++;
    always @(grid[2][1].data) woken[1]++;
    always @(plain.entries[1]) woken[2]++;
    always @(choice.pair) woken[3]++;
    always @(vast) woken[4]++;
    always @(bus.lanes[1]) woken[5]++;
    always @(held) woken[6]++;
    always @(plain.number) woken[7]++;
  end

  task automatic by_reference(ref entry_t entry, input int start);
    entry.id = 7'h55;
    entry.data[start+:8] = 8'hc3;
  endtask

  function automatic entry_t of_a_local(int start);
    entry_t mine[2];
    mine[0] = '0;
    mine[1] = '1;
    mine[start].data[start+60+:12] = 12'hfff;
    mine[start].valid = 1'b1;
    mine[start+5].id = 7'h7f;
    return mine[start];
  endfunction

  function automatic logic [31:0] of_a_static(int start);
    static entry_t still[2] = '{default: '0};
    still[start].tail[4+:4] = still[start].tail[4+:4] + 4'h1;
    return still[start].tail;
  endfunction

  task run;
    grid = '{default: '0};
    plain.number = 0;
    plain.name = "none";
    plain.entries = '{default: '0};
    vast = '0;
    resized = new[2];
    resized[0] = '0;
    resized[1] = '0;
    bus.lanes = '{default: 16'h0};
    holder = new;
    holder.entries = '{default: '0};
    #1;

    narrow[3:0] = 4'h9;
    narrow[7] = 1'b1;
    bit_at = 6;
    narrow[bit_at+:4] = 4'b0010;
    #1;
    if (narrow !== 8'h89) $fatal(1, "narrow was %h, expected 89", narrow);
    bit_at = -2;
    narrow[bit_at+:4] = 4'b0111;
    #1;
    if (narrow !== 8'h89) $fatal(1, "narrow was %h, expected 89", narrow);
    narrow[nowhere+:4] = 4'hf;
    narrow[nowhere] = 1'b1;

    at = 2;
    grid[at][1].data = 64'h0123_4567_89ab_cdef;
    grid[at][1].tail[31:24] <= 8'h5a;
    grid[at][1].valid <= 1'b1;
    at = 4;
    grid[at][1].valid = 1'b1;
    grid[nowhere][0].id = 7'h7f;
    at = -1;
    grid[at][0].id <= 7'h7f;
    #1;
    foreach (grid[i, j])
      if (grid[i][j] !== (i == 2 && j == 1 ?
          {1'b1, 7'h0, 64'h0123_4567_89ab_cdef, 32'h5a00_0000} : 104'h0))
        $fatal(1, "grid[%0d][%0d] was %h", i, j, grid[i][j]);

    at = 1;
    plain.number = 7;
    plain.number[3+:2] <= 2'b11;
    plain.name = "some";
    plain.entries[at].id[6:3] = 4'b1010;
    plain.entries[at+2].id = 7'h7f;
    #1;
    if (plain.number !== 31) $fatal(1, "plain.number was %0d", plain.number);
    if (plain.name != "some") $fatal(1, "plain.name was %s", plain.name);
    if (plain.entries[0] !== '0 || plain.entries[2] !== '0 ||
        plain.entries[1] !== {1'b0, 7'h50, 96'h0})
      $fatal(1, "plain.entries was %p", plain.entries);

    choice.pair.lo[7:4] = 4'h2;
    choice.pair.hi <= 8'h81;
    #1;
    if (choice.pair !== 16'h812f)
      $fatal(1, "choice.pair was %h, expected 812f", choice.pair);

    bit_at = 2990;
    vast[bit_at+:100] = '1;
    vast[1000+:1500] <= {1500{1'b1}};
    vast[60+:8] = 8'ha5;
    #1;
    if (vast !== {{10{1'b1}}, 490'h0, {1500{1'b1}}, 932'h0, 8'ha5, 60'h0})
      $fatal(1, "vast was %h", vast);

    at = 1;
    resized[at].data[32+:32] = 32'hfeed_f00d;
    resized[at+1].id = 7'h7f;
    if (resized[1] !== {8'h0, 64'hfeed_f00d_0000_0000, 32'h0})
      $fatal(1, "resized[1] was %h", resized[1]);

    through.lanes[at][8+:4] = 4'h6;
    through.lanes[at][3:0] <= 4'h7;
    #1;
    if (bus.lanes[1] !== 16'h0607 || bus.lanes[0] !== 16'h0)
      $fatal(1, "bus.lanes was %p", bus.lanes);

    holder.entries[at].tail[7:0] = 8'h11;
    holder.entries[at].tail[15:8] <= 8'h22;
    holder.count[4] = 1'b1;
    #1;
    if (holder.entries[1] !== {72'h0, 32'h2211} || holder.count !== 16)
      $fatal(1, "holder was %p", holder);

    by_reference(grid[0][0], 60);
    if (grid[0][0] !== {1'b0, 7'h55, 64'h3000_0000_0000_0000, 32'h0})
      $fatal(1, "grid[0][0] was %h", grid[0][0]);
    at = 0;
    if (of_a_local(at) !== {1'b1, 7'h0, 64'hf000_0000_0000_0000, 32'h0})
      $fatal(1, "a local's element was %h", of_a_local(at));
    void'(of_a_static(at));
    if (of_a_static(at) !== 32'h20)
      $fatal(1, "a static variable's element was not 20 at its second write");

    // A forced variable takes no other write until it is released, and then
    // holds what it was forced to until the next (LRM 10.6.2).
    force held = 16'habcd;
    held[7:0] = 8'h00;
    #1;
    if (held !== 16'habcd) $fatal(1, "held was %h while forced", held);
    release held;
    held[15:12] = 4'h1;
    #1;
    if (held !== 16'h1bcd) $fatal(1, "held was %h, expected 1bcd", held);
  endtask
endmodule

module Top;
  Written #(.WAITED_ON(0)) quiet ();
  Written #(.WAITED_ON(1)) waited ();

  initial begin
    quiet.run();
    waited.run();
    foreach (waited.woken[i]) begin
      if (waited.woken[i] == 0) $fatal(1, "wait %0d saw no change", i);
      if (quiet.woken[i] != 0) $fatal(1, "a wait ran where there is none");
    end
    $display("All checks passed");
    $finish;
  end
endmodule

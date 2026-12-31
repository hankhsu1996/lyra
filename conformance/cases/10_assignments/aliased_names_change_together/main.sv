// The members of an alias list are names of the same physical net (LRM 10.11),
// so a position they share has one value at any moment, whichever name reads
// it. A driver giving that position a new value changes it under every name at
// once: an event expression reading it through two names never sees the two
// differ (LRM 9.4.2), and anything that runs when it changes reads the new
// value through each (LRM 19.3). A driver of a whole vector changes every bit
// it gives in one update, so the same holds of two of its bits that lie on
// either side of where an alias ends.
//
// Every such change is an update event of the net, however the names meet: two
// parts of one vector made one net through ports of an instance that aliases
// them, and a change of one alias name that a driver of another name carries
// while the first change is being taken in. An update that such a driver then
// undoes in the same time step was still an event, and an event expression
// qualified by the value it gave reads that value (LRM 9.4.2.3).
module Tie (inout wire [3:0] x, inout wire [3:0] y);
  alias x = y;
endmodule

module Top;
  logic [7:0] source = 8'h00;
  wire [15:0] bus;
  wire [7:0] low;
  alias low = bus[7:0];
  assign bus[7:0] = source;

  logic [15:0] whole = 16'h0000;
  wire [15:0] wide;
  wire [3:0] middle;
  alias middle = wide[9:6];
  assign wide = whole;

  logic [3:0] nibble = 4'h0;
  wire [7:0] doubled;
  Tie tie (.x(doubled[3:0]), .y(doubled[7:4]));
  assign doubled = {nibble, nibble};

  logic [1:0] pair = 2'b00;
  wire [1:0] carried;
  wire first, second;
  alias first = carried[0];
  alias second = carried[1];
  assign carried = pair;
  assign (weak0, weak1) second = first;

  logic [1:0] pull = 2'b10;
  wire [1:0] kept;
  wire kept_low, kept_high;
  alias kept_low = kept[0];
  alias kept_high = kept[1];
  assign kept = pull;
  assign (weak0, weak1) kept_high = kept_low;

  logic [191:0] span = '0;
  wire [191:0] broad;
  wire ends;
  alias ends = broad[0];
  alias ends = broad[130];
  assign broad = span;

  int unknown_ends = 0;
  int mismatched_names = 0;
  int mismatched_halves = 0;
  bit doubled_seen = 0;
  int carried_rises = 0;
  int kept_falls = 0;
  initial
    forever begin
      @(bus[0] ^ low[0]);
      mismatched_names++;
    end
  initial
    forever begin
      @(wide[0] ^ wide[8]);
      mismatched_halves++;
    end
  initial begin
    @(doubled iff doubled == 8'h55);
    doubled_seen = 1;
  end
  initial
    forever begin
      @(posedge carried[1]);
      carried_rises++;
    end
  // From #1, once time zero has settled the drivers in whatever order it took
  // them.
  initial
    #1
    forever begin
      @(negedge kept[1] iff kept[1] === 1'b0);
      kept_falls++;
    end

  // Both of the bits one driver gives this net change together, so it is never
  // unknown between them.
  initial
    #1
    forever begin
      @(ends iff ends === 1'bx);
      unknown_ends++;
    end

  covergroup through_low @(posedge bus[0]);
    coverpoint low[0] {bins one = {1'b1};}
  endgroup
  covergroup through_bus @(posedge low[0]);
    coverpoint bus[0] {bins one = {1'b1};}
  endgroup
  through_low sampled_low = new;
  through_bus sampled_bus = new;

  initial begin
    #1 source = 8'h01;
    whole = 16'h0101;
    nibble = 4'h5;
    pair = 2'b11;
    #1 source = 8'h00;
    whole = 16'h0000;
    span = (192'b1 << 0) | (192'b1 << 65) | (192'b1 << 130);
    pull = 2'bz1;
    #1 source = 8'hff;
    whole = 16'hffff;
    span = '0;
  end

  final begin
    if (ends !== 1'b0) $fatal(1, "ends settled at %b", ends);
    if (unknown_ends != 0)
      $fatal(1, "ends was unknown %0d times", unknown_ends);
    if (mismatched_names != 0)
      $fatal(1, "bus[0] and low[0] differed %0d times", mismatched_names);
    if (mismatched_halves != 0)
      $fatal(1, "wide[0] and wide[8] differed %0d times", mismatched_halves);
    if (!doubled_seen) $fatal(1, "no wait on doubled saw it become 8'h55");
    if (carried_rises != 1)
      $fatal(1, "carried[1] rose %0d times", carried_rises);
    if (kept_falls != 1)
      $fatal(1, "kept[1] fell to 0 %0d times", kept_falls);
    if (sampled_low.get_coverage() != 100.0)
      $fatal(1, "low[0] read %0.0f%% at the edge of bus[0]",
             sampled_low.get_coverage());
    if (sampled_bus.get_coverage() != 100.0)
      $fatal(1, "bus[0] read %0.0f%% at the edge of low[0]",
             sampled_bus.get_coverage());
    $display("All checks passed");
  end
endmodule

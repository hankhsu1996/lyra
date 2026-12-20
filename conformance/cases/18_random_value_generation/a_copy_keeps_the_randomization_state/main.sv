// A shallow copy takes the copied object's internal state for randomization
// (LRM 8.12): its generator's state (LRM 18.14), which constraint blocks are
// off (LRM 18.9), which random variables are off (LRM 18.8), and where each
// `randc` variable is in its cycle (LRM 18.4.2), down to a single entry of an
// associative array or a member of one element of an array of structures.
// From there the two are separate objects, each with its own state.
typedef struct {
  rand bit [7:0] x;
  rand bit [7:0] y;
} pair_t;

class Packet;
  rand bit [7:0] payload;
  rand bit [7:0] other;
  randc bit [1:0] slot;
  rand bit [7:0] entries[int];
  rand pair_t pairs[2];
  constraint bounded { payload < 16; }
endclass

module Top;
  int checks_done;

  // The generator: both draw the same from the same state, and then each
  // goes on from its own.
  initial begin
    automatic Packet a = new;
    automatic Packet b;
    void'(a.randomize());
    b = new a;
    if (!a.randomize() || !b.randomize()) $fatal(1, "a randomize call failed");
    if (a.payload != b.payload || a.other != b.other)
      $fatal(1, "the copy drew %0d/%0d where the source drew %0d/%0d",
             b.payload, b.other, a.payload, a.other);
    void'(a.randomize());
    void'(a.randomize());
    a.srandom(1);
    b.srandom(1);
    void'(a.randomize());
    void'(b.randomize());
    if (a.payload != b.payload) $fatal(1, "a reseeded copy drew apart from its source");
    checks_done++;
  end

  // Modes.
  initial begin
    automatic Packet a = new;
    automatic Packet b;
    a.other.rand_mode(0);
    a.bounded.constraint_mode(0);
    a.other = 200;
    a.entries[4] = 9;
    a.entries[5] = 9;
    a.entries[5].rand_mode(0);
    a.pairs[1].y.rand_mode(0);
    a.pairs[1].y = 33;
    b = new a;
    if (b.other.rand_mode() != 0) $fatal(1, "the copy's random variable is on");
    if (b.bounded.constraint_mode() != 0) $fatal(1, "the copy's constraint block is on");
    if (b.payload.rand_mode() != 1) $fatal(1, "the copy turned another variable off");
    if (b.entries[5].rand_mode() != 0 || b.entries[4].rand_mode() != 1)
      $fatal(1, "the copy's entries took other modes");
    if (b.pairs[1].y.rand_mode() != 0 || b.pairs[0].y.rand_mode() != 1)
      $fatal(1, "the copy's members took other modes");
    void'(b.randomize());
    if (b.other != 200) $fatal(1, "a variable off in the copy was chosen");
    if (b.entries[5] != 9 || b.pairs[1].y != 33)
      $fatal(1, "a part off in the copy was chosen");

    // Each object's modes are its own from here.
    b.other.rand_mode(1);
    if (a.other.rand_mode() != 0) $fatal(1, "turning the copy's variable on turned the source's on");
    a.bounded.constraint_mode(1);
    if (b.bounded.constraint_mode() != 0) $fatal(1, "turning the source's block on turned the copy's on");
    checks_done++;
  end

  // A `randc` variable's cycle: the copy goes on where the source was.
  initial begin
    automatic Packet a = new;
    automatic Packet b;
    automatic bit [3:0] seen;
    void'(a.randomize());
    seen[a.slot] = 1;
    b = new a;
    repeat (3) begin
      void'(b.randomize());
      if (seen[b.slot]) $fatal(1, "the copy drew %0d again within the cycle", b.slot);
      seen[b.slot] = 1;
    end
    if (seen != 4'b1111) $fatal(1, "the copy's cycle covered %b", seen);
    checks_done++;
  end

  final begin
    if (checks_done !== 3) $fatal(1, "%0d of 3 groups of checks ran", checks_done);
    $display("All checks passed");
  end
endmodule

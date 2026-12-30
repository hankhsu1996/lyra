// A net shows what its drivers give as they stand (LRM 6.5, 6.6), so it follows
// each change of any of them and holds between two: a driver of one bit of a
// vector net, one of two drivers of a bit (LRM 6.6.1, 6.6.3), a gate primitive
// (LRM 28.4), a three-state driver whether its data or its enable moved (LRM
// 28.6), one that lets go of a net that is pulled (LRM 6.6.5) or keeps its
// charge (LRM 6.6.4), and one that reads two bits which move apart. Every one
// of them is moved over and over with nothing to show for it before it counts.
module Drivers #(int COUNT = 1);
  logic clock = 1'b0, other = 1'b0;
  logic open[COUNT] = '{default: 1'b0};
  logic beside[COUNT] = '{default: 1'bz};
  logic data[COUNT] = '{default: 1'b0};

  wire [COUNT-1:0] gated, anded, shared, enabled, passed, both;
  wor [COUNT-1:0] either;
  tri1 [COUNT-1:0] pulled;
  trireg [COUNT-1:0] kept;

  for (genvar i = 0; i < COUNT; i++) begin : driver_of
    assign gated[i] = clock & open[i];
    and (anded[i], clock, open[i]);
    assign shared[i] = clock & open[i];
    assign shared[i] = beside[i];
    assign either[i] = clock & open[i];
    assign either[i] = other & open[i];
    bufif1 (enabled[i], data[i], clock);
    bufif1 (passed[i], clock, open[i]);
    assign both[i] = clock & other & open[i];
    assign pulled[i] = open[i] ? clock : 1'bz;
    assign kept[i] = open[i] ? clock : 1'bz;
  end

  logic charge[COUNT];

  task automatic One(string name, int i, logic got, expected);
    if (got !== expected)
      $fatal(1, "%s[%0d] of %0d was %b, expected %b: clock %b other %b open %b",
             name, i, COUNT, got, expected, clock, other, open[i]);
  endtask

  // What two drivers of equal strength make of a bit of a `wire`.
  function automatic logic Together(logic a, b);
    if (a === 1'bz) return b;
    if (b === 1'bz) return a;
    return a === b ? a : 1'bx;
  endfunction

  task automatic Check();
    #1;
    for (int i = 0; i < COUNT; i++) begin
      automatic logic through = clock & open[i];
      if (open[i] && clock !== 1'bz) charge[i] = clock;
      One("gated", i, gated[i], through);
      One("anded", i, anded[i], through);
      One("shared", i, shared[i], Together(through, beside[i]));
      One("either", i, either[i], through | (other & open[i]));
      if (!$isunknown(clock))
        One("enabled", i, enabled[i], clock ? data[i] : 1'bz);
      // A three-state gate gives an x where its data is a z.
      One("passed", i, passed[i], open[i] ? clock & 1'b1 : 1'bz);
      One("both", i, both[i], through & other);
      One("pulled", i, pulled[i], open[i] && clock !== 1'bz ? clock : 1'b1);
      One("kept", i, kept[i], charge[i]);
    end
  endtask

  task automatic Move(int times);
    repeat (times) begin
      clock = 1'b1;
      Check();
      clock = 1'b0;
      Check();
      other = !other;
      Check();
    end
  endtask

  task automatic Run();
    Check();
    Move(7);
    // One of them opens, at either value of the clock, and shuts at the other.
    open[COUNT/2] = 1'b1;
    Check();
    Move(5);
    clock = 1'b1;
    Check();
    open[COUNT/2] = 1'b0;
    Check();
    Move(5);
    clock = 1'b1;
    Check();
    open[COUNT-1] = 1'b1;
    Check();
    Move(5);
    open[COUNT-1] = 1'b0;
    Check();
    Move(5);

    // The other driver of a bit moves, and lets go again.
    beside[COUNT/2] = 1'b1;
    Check();
    Move(5);
    beside[COUNT/2] = 1'b0;
    Check();
    Move(5);
    beside[COUNT/2] = 1'bz;
    Check();

    // A three-state driver's data moves while it is enabled and while it is not.
    data[0] = 1'b1;
    Check();
    Move(5);
    clock = 1'b1;
    Check();
    data[0] = 1'b0;
    Check();
    data[0] = 1'b1;
    Check();
    Move(5);

    // A force hides bits whose drivers give over and over what they gave, and
    // the release shows it (LRM 10.6.2).
    force gated[0] = 1'b1;
    force shared[0] = 1'b1;
    #1;
    One("forced gated", 0, gated[0], 1'b1);
    One("forced shared", 0, shared[0], 1'b1);
    repeat (6) begin
      clock = !clock;
      #1;
    end
    One("forced gated", 0, gated[0], 1'b1);
    release gated[0];
    release shared[0];
    Check();
    Move(5);

    // A clock that is unknown, or drives nothing, shows through what is open.
    for (int i = 0; i < COUNT; i += 2) open[i] = 1'b1;
    Check();
    Move(5);
    clock = 1'bx;
    Check();
    clock = 1'bz;
    Check();
    clock = 1'b1;
    Check();
    for (int i = 0; i < COUNT; i++) open[i] = 1'b0;
    Move(5);
    clock = 1'bz;
    Check();
    clock = 1'bx;
    Check();
    Move(2);
  endtask
endmodule

module Top;
  Drivers #(.COUNT(1)) one ();
  Drivers #(.COUNT(3)) few ();
  Drivers #(.COUNT(40)) many ();
  Drivers #(.COUNT(100)) wide ();

  initial begin
    fork
      one.Run();
      few.Run();
      many.Run();
      wide.Run();
    join
    $display("All checks passed");
  end
endmodule

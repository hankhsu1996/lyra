// A name a sequence body writes is looked up from the scope declaring the
// sequence outward, as any name written there is (LRM 16.8, 23.9), and a
// hierarchical name goes on from where its first part is found (LRM 23.6). So
// a sequence reached in one interface instance reads that instance, whether
// what it names is declared around its generate block, in another block, or in
// an instance below, and whether it names a variable, a clocking block, a
// function or another sequence. Two instances reached through two ports tick a
// different number of times, and each count is of its own.
interface Inner;
  logic clk = 0;
  sequence ticks;
    @(posedge clk) 1;
  endsequence
endinterface

interface Outer;
  logic clk = 0;
  localparam int kSecond = 1;
  Inner inner ();
  always @(clk) inner.clk = clk;

  clocking cb @(posedge clk);
  endclocking
  function automatic bit level();
    return clk;
  endfunction
  sequence ticks;
    @(posedge clk) 1;
  endsequence

  if (1) begin : signal
    logic copy;
    assign copy = clk;
  end
  for (genvar i = 0; i < 2; i++) begin : each
    logic copy;
    assign copy = i == kSecond ? clk : 1'b0;
    sequence outside;
      @(posedge clk) 1;
    endsequence
    sequence own;
      @(posedge copy) 1;
    endsequence
  end

  if (1) begin : g
    if (1) begin : h
      sequence outside;
        @(posedge clk) 1;
      endsequence
    end
    sequence below;
      @(posedge inner.clk) 1;
    endsequence
    sequence by_block;
      @(cb) 1;
    endsequence
    sequence by_function;
      @(posedge level()) 1;
    endsequence
    sequence by_sequence;
      ticks;
    endsequence
  end

  sequence below;
    @(posedge inner.clk) 1;
  endsequence
  sequence beside;
    @(posedge signal.copy) 1;
  endsequence
  sequence selected;
    @(posedge each[kSecond].copy) 1;
  endsequence
  sequence through_below;
    inner.ticks;
  endsequence
endinterface

module Reader (Outer port);
  int count[13] = '{default: 0};
  assert property (port.each[0].outside) count[0]++;
  assert property (port.each[1].outside) count[1]++;
  assert property (port.each[1].own) count[2]++;
  assert property (port.g.h.outside) count[3]++;
  assert property (port.g.below) count[4]++;
  assert property (port.g.by_block) count[5]++;
  assert property (port.g.by_function) count[6]++;
  assert property (port.g.by_sequence) count[7]++;
  assert property (port.below) count[8]++;
  assert property (port.beside) count[9]++;
  assert property (port.selected) count[10]++;
  assert property (port.through_below) count[11]++;
  assert property (port.each[0].own) count[12]++;
endmodule

// The same reached in the module's own generate blocks. The select a block
// writes is read in that block and not in the one it picks, though both
// declare the index it reads.
module Own;
  logic clk = 0;
  for (genvar i = 0; i < 2; i++) begin : each
    logic copy;
    assign copy = i == 1 ? clk : 1'b0;
    sequence outside;
      @(posedge clk) 1;
    endsequence
    sequence own;
      @(posedge copy) 1;
    endsequence
    int same = 0;
    int other = 0;
    assert property (each[i].own) same++;
    assert property (each[1 - i].own) other++;
  end
  int outside = 0;
  int idle = 0;
  int ticking = 0;
  assert property (each[1].outside) outside++;
  assert property (each[0].own) idle++;
  assert property (each[1].own) ticking++;
endmodule

module Top;
  Outer one ();
  Outer two ();
  Reader reads_one (one);
  Reader reads_two (two);
  Own own ();

  initial begin
    repeat (3) begin
      #1 one.clk = 1;
      #1 one.clk = 0;
    end
    repeat (4) begin
      #1 two.clk = 1;
      #1 two.clk = 0;
    end
    repeat (2) begin
      #1 own.clk = 1;
      #1 own.clk = 0;
    end
    #1;
    for (int i = 0; i < 12; i++) begin
      if (reads_one.count[i] !== 3)
        $fatal(1, "name %0d in one: %0d, expected 3", i, reads_one.count[i]);
      if (reads_two.count[i] !== 4)
        $fatal(1, "name %0d in two: %0d, expected 4", i, reads_two.count[i]);
    end
    if (reads_one.count[12] !== 0 || reads_two.count[12] !== 0)
      $fatal(1, "the first block's own clock never ticks: %0d and %0d",
             reads_one.count[12], reads_two.count[12]);
    if (own.outside !== 2)
      $fatal(1, "own.outside: %0d, expected 2", own.outside);
    if (own.idle !== 0) $fatal(1, "own.idle: %0d, expected 0", own.idle);
    if (own.ticking !== 2)
      $fatal(1, "own.ticking: %0d, expected 2", own.ticking);
    if (own.each[0].same !== 0 || own.each[1].same !== 2)
      $fatal(1, "a block's own sequence: %0d and %0d, expected 0 and 2",
             own.each[0].same, own.each[1].same);
    if (own.each[0].other !== 2 || own.each[1].other !== 0)
      $fatal(1, "the other block's sequence: %0d and %0d, expected 2 and 0",
             own.each[0].other, own.each[1].other);
    $display("All checks passed");
  end
endmodule

// options: --compat all
// Variables a design's foreign half writes, and forces a part of under the
// reading that lets a force take one (LRM 38.34, 10.6.2).
module Top;
  import "DPI-C" context function void ask();

  int count;
  event reached;
  logic [7:0] bits;
  int resized[];

  initial begin
    resized = new[2];
    ask();
  end
endmodule

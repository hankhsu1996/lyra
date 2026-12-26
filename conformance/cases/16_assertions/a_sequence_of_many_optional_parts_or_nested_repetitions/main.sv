// Every part of a concatenation may be one that matches empty (LRM 16.9.2.1),
// and a repetition may hold others at any depth (LRM 16.9.2), so a sequence has
// more ways through it than can be gone over one by one. Whether a match of one
// can end with a match of another is still told by its text (LRM 16.9.6), and a
// value set before a repetition is read past it (LRM 16.10).
module Top;
  logic clk = 0;
  always #5 clk = ~clk;

  int k = 0;
  always @(posedge clk) k <= k + 1;

  // At the tick k, `a` holds where k is 0 or 4, `b[k - 1]` alone of `b`, and `c`
  // before 4.
  wire a = k == 0 || k == 4;
  wire [39:0] b = k == 0 ? 40'd0 : 40'd1 << (k - 1);
  wire c = k < 4;
  int optional = 0;
  c_optional: cover property (
      @(posedge clk)
      (a
       ##1 b[0][*0:1] ##1 b[1][*0:1] ##1 b[2][*0:1] ##1 b[3][*0:1]
       ##1 b[4][*0:1] ##1 b[5][*0:1] ##1 b[6][*0:1] ##1 b[7][*0:1]
       ##1 b[8][*0:1] ##1 b[9][*0:1] ##1 b[10][*0:1] ##1 b[11][*0:1]
       ##1 b[12][*0:1] ##1 b[13][*0:1] ##1 b[14][*0:1] ##1 b[15][*0:1]
       ##1 b[16][*0:1] ##1 b[17][*0:1] ##1 b[18][*0:1] ##1 b[19][*0:1]
       ##1 b[20][*0:1] ##1 b[21][*0:1] ##1 b[22][*0:1] ##1 b[23][*0:1]
       ##1 b[24][*0:1] ##1 b[25][*0:1] ##1 b[26][*0:1] ##1 b[27][*0:1]
       ##1 b[28][*0:1] ##1 b[29][*0:1] ##1 b[30][*0:1] ##1 b[31][*0:1]
       ##1 b[32][*0:1] ##1 b[33][*0:1] ##1 b[34][*0:1] ##1 b[35][*0:1]
       ##1 b[36][*0:1] ##1 b[37][*0:1] ##1 b[38][*0:1] ##1 b[39][*0:1])
      intersect c[*3]) optional++;

  int x = 7;
  wire [39:0] t = '1;
  int nested = 0;
  int nested_at = 0;
  property Nested;
    int y;
    @(posedge clk) (k == 0, y = x) ##1
        ((((((((((((((((((((((((((((((((((((((((x == y)[*1:$] ##1 t[0]
        )[*1:$] ##1 t[1] )[*1:$] ##1 t[2] )[*1:$] ##1 t[3] )[*1:$] ##1 t[4]
        )[*1:$] ##1 t[5] )[*1:$] ##1 t[6] )[*1:$] ##1 t[7] )[*1:$] ##1 t[8]
        )[*1:$] ##1 t[9] )[*1:$] ##1 t[10] )[*1:$] ##1 t[11] )[*1:$] ##1 t[12]
        )[*1:$] ##1 t[13] )[*1:$] ##1 t[14] )[*1:$] ##1 t[15]
        )[*1:$] ##1 t[16] )[*1:$] ##1 t[17] )[*1:$] ##1 t[18]
        )[*1:$] ##1 t[19] )[*1:$] ##1 t[20] )[*1:$] ##1 t[21]
        )[*1:$] ##1 t[22] )[*1:$] ##1 t[23] )[*1:$] ##1 t[24]
        )[*1:$] ##1 t[25] )[*1:$] ##1 t[26] )[*1:$] ##1 t[27]
        )[*1:$] ##1 t[28] )[*1:$] ##1 t[29] )[*1:$] ##1 t[30]
        )[*1:$] ##1 t[31] )[*1:$] ##1 t[32] )[*1:$] ##1 t[33]
        )[*1:$] ##1 t[34] )[*1:$] ##1 t[35] )[*1:$] ##1 t[36]
        )[*1:$] ##1 t[37] )[*1:$] ##1 t[38] )[*1:$] ##1 t[39]
        ##1 x == y;
  endproperty
  c_nested: cover property (Nested) begin
    nested++;
    nested_at = $sampled(k);
  end

  initial #505 $finish;

  final begin
    // From 0, `b[0]` and `b[1]` are at the next two ticks; from 4 `c` does not
    // hold.
    if (optional !== 1)
      $fatal(1, "optional parts: covered %0d times, expected 1", optional);
    // The innermost takes a tick at least and each around it one more.
    if (nested !== 1 || nested_at !== 42)
      $fatal(1, "nested repetitions: covered %0d times, last at %0d, %s",
             nested, nested_at, "expected 1 at 42");
    $display("All checks passed");
  end
endmodule

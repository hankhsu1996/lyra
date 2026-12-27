// A constant part-select whose bounds are a vector net's own declared range
// names every bit of the net, so a continuous assignment to it drives the
// whole net (LRM 10.3.2, 11.5.1). That holds in whichever direction the range
// was declared, for a packed structure as for a vector, whether the right-hand
// side is computed or names every bit of another net or variable, and where a
// port is connected to such a select (LRM 23.3.3). The select is unsigned
// whatever the net is (LRM 11.8.1), and the net keeps its own signedness. The
// net still resolves with its other drivers (LRM 6.6.1, 28.12), is overridden
// by a force and shows its drivers once released (LRM 10.6.2), and a source
// that is forced or written passes its value on. A select as wide as the net
// that starts past its first bit names only the bits it reaches, and the rest
// stay undriven (LRM 11.5.1).
typedef struct packed {
  logic [3:0] hi;
  logic [3:0] lo;
} pair_t;

module Stage #(
    parameter int W = 8
) (
    input  wire [W-1:0] in,
    output wire [W-1:0] out
);
  wire [W-1:0] inverted;
  assign inverted[W-1:0] = ~in[W-1:0];
  assign out[W-1:0] = inverted[W-1:0];
endmodule

module Window #(
    parameter int K = 0
) (
    input logic [7:0] in
);
  wire [7:0] w;
  assign w[K+:8] = in;
endmodule

module Top;
  logic [7:0] a = 8'h0f;
  logic signed [7:0] s = -8'sd2;
  logic [99:0] wide = '0;

  wire [7:0] computed, copied, chained;
  assign computed[7:0] = a + 8'd1;
  assign copied[7:0] = a[7:0];
  assign chained[7:0] = copied[7:0];

  wire [0:7] ascending;
  assign ascending[0:7] = a ^ 8'hff;

  wire signed [7:0] negative, negative_copy;
  wire [7:0] unsigned_copy;
  assign negative[7:0] = s + 8'sd1;
  assign negative_copy[7:0] = s[7:0];
  assign unsigned_copy[7:0] = s[7:0];

  wire pair_t pair;
  assign pair[7:0] = {a[3:0], a[7:4]};
  wire [3:0][7:0] matrix;
  assign matrix[3:0] = {4{a}};

  wire [99:0] flipped, flipped_copy;
  assign flipped[99:0] = ~wide;
  assign flipped_copy[99:0] = flipped[99:0];

  wire [7:0] shared;
  assign shared[7:0] = a & 8'hff;
  assign shared[7:0] = 8'hzz;
  assign shared[3:0] = 4'b0000;

  wire [7:0] left, right;
  assign {left[7:0], right[7:0]} = {a, ~a};

  wire [7:0] staged;
  Stage stage (.in(copied[7:0]), .out(staged[7:0]));
  wire [15:0] staged_wide;
  Stage #(.W(16)) stage_wide (.in({a, a}), .out(staged_wide[15:0]));

  wire [7:0] late;
  assign #3 late[7:0] = a[7:0];

  Window #(.K(0)) window (.in(a));
  Window #(.K(4)) shifted (.in(a));

  int changes = 0;
  always @(chained) changes++;
  int seen;

  initial begin
    #1;
    if (computed !== 8'h10) $fatal(1, "computed was %h, expected 10", computed);
    if (copied !== 8'h0f) $fatal(1, "copied was %h, expected 0f", copied);
    if (chained !== 8'h0f) $fatal(1, "chained was %h, expected 0f", chained);
    if (ascending !== 8'hf0)
      $fatal(1, "ascending was %h, expected f0", ascending);
    if (negative !== -8'sd1 || negative >= 0)
      $fatal(1, "negative was %0d, expected -1", negative);
    if (negative_copy !== -8'sd2 || negative_copy >= 0)
      $fatal(1, "negative_copy was %0d, expected -2", negative_copy);
    if (unsigned_copy !== 8'd254)
      $fatal(1, "unsigned_copy was %0d, expected 254", unsigned_copy);
    if (pair.hi !== 4'hf || pair.lo !== 4'h0)
      $fatal(1, "pair was %h %h, expected f 0", pair.hi, pair.lo);
    if (matrix !== 32'h0f0f0f0f)
      $fatal(1, "matrix was %h, expected 0f0f0f0f", matrix);
    if (flipped !== '1 || flipped_copy !== '1)
      $fatal(1, "flipped was %h and its copy %h", flipped, flipped_copy);
    if (shared !== 8'b0000_xxxx)
      $fatal(1, "shared was %b, expected 0000xxxx", shared);
    if (left !== 8'h0f || right !== 8'hf0)
      $fatal(1, "left, right were %h %h, expected 0f f0", left, right);
    if (staged !== 8'hf0) $fatal(1, "staged was %h, expected f0", staged);
    if (staged_wide !== 16'hf0f0)
      $fatal(1, "staged_wide was %h, expected f0f0", staged_wide);
    if (window.w !== 8'h0f)
      $fatal(1, "window.w was %h, expected 0f", window.w);
    if (shifted.w !== 8'hfz)
      $fatal(1, "shifted.w was %h, expected fz", shifted.w);

    seen = changes;
    a = 8'h3c;
    wide[64] = 1'b1;
    #1;
    if (chained !== 8'h3c || changes !== seen + 1)
      $fatal(1, "chained was %h after %0d changes, expected 3c after 1",
             chained, changes - seen);
    if (flipped_copy !== ~(100'd1 << 64))
      $fatal(1, "flipped_copy was %h", flipped_copy);
    if (staged !== 8'hc3) $fatal(1, "staged was %h, expected c3", staged);
    if (shared !== 8'b0011_xx00)
      $fatal(1, "shared was %b, expected 0011xx00", shared);

    // Forced, a net passes its value on, and its drivers go on underneath.
    force copied = 8'h55;
    force computed[7:0] = 8'h66;
    a = 8'h81;
    #1;
    if (chained !== 8'h55) $fatal(1, "chained was %h, expected 55", chained);
    if (computed !== 8'h66)
      $fatal(1, "computed was %h, expected 66", computed);
    release copied;
    release computed[7:0];
    #1;
    if (chained !== 8'h81) $fatal(1, "chained was %h, expected 81", chained);
    if (computed !== 8'h82)
      $fatal(1, "computed was %h, expected 82", computed);

    #3;
    if (late !== 8'h81) $fatal(1, "late was %h, expected 81", late);
    $display("All checks passed");
  end
endmodule

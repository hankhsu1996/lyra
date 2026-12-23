// Each access function of an open array has a form for one, two and three
// indices and one taking any number as variable arguments, and all of them
// name one element (LRM Annex H.12.3): the copies of a packed element to and
// from canonical form (H.12.5), the reads and writes of a scalar one (H.12.6),
// and the address of one of a type compatible with C (H.12.4). A packed
// element wider than 32 bits is more than one group of its canonical form
// (H.7.7), every one of which a copy moves.
module Top;
  import "DPI-C" function int one(
      inout bit [39:0] b[], inout logic [39:0] l[], inout bit s[],
      inout logic t[], inout int n[]);
  import "DPI-C" function int two(
      inout bit [39:0] b[][], inout logic [39:0] l[][], inout bit s[][],
      inout logic t[][], inout int n[][]);
  import "DPI-C" function int three(
      inout bit [39:0] b[][][], inout logic [39:0] l[][][],
      inout bit s[][][], inout logic t[][][], inout int n[][][]);

  // Each element's value follows from its position alone, so one reached
  // through another element's indices differs. The foreign side inverts a
  // packed element, keeping its unknown bits, and a scalar bit, moves a scalar
  // logic from 0 to 1 to z to x to 0, and adds 100 to an int.
  function automatic bit [39:0] wide_at(int p);
    return {8'(p + 1), 32'(p * 65537 + 3)};
  endfunction
  function automatic logic [39:0] unknown_at(int p);
    return {4'bxz01, 4'(p), 28'(p * 4097), 4'b10zx};
  endfunction
  function automatic logic [39:0] unknown_after(int p);
    return {4'bxz10, ~4'(p), ~28'(p * 4097), 4'b01zx};
  endfunction
  function automatic logic scalar_at(int p);
    case (p % 4)
      0: return 1'b0;
      1: return 1'b1;
      2: return 1'bz;
      default: return 1'bx;
    endcase
  endfunction

`define FILL(P, AT) \
    b``AT = wide_at(P); \
    l``AT = unknown_at(P); \
    s``AT = 1'(P); \
    t``AT = scalar_at(P); \
    n``AT = P;

`define CHECK(RANK, P, AT) \
    if (b``AT !== ~wide_at(P)) \
      $fatal(1, "%0d indices, element %0d: b is %h", RANK, P, b``AT); \
    if (l``AT !== unknown_after(P)) \
      $fatal(1, "%0d indices, element %0d: l is %b", RANK, P, l``AT); \
    if (s``AT !== ~1'(P)) \
      $fatal(1, "%0d indices, element %0d: s is %b", RANK, P, s``AT); \
    if (t``AT !== scalar_at(P + 1)) \
      $fatal(1, "%0d indices, element %0d: t is %b", RANK, P, t``AT); \
    if (n``AT !== P + 100) \
      $fatal(1, "%0d indices, element %0d: n is %0d", RANK, P, n``AT);

  initial begin
    begin
      automatic bit [39:0] b[6];
      automatic logic [39:0] l[6];
      automatic bit s[6];
      automatic logic t[6];
      automatic int n[6];
      automatic int agreed;
      foreach (b[i]) begin `FILL(i, [i]) end
      agreed = one(b, l, s, t, n);
      if (agreed !== 1) $fatal(1, "the forms for one index disagree");
      foreach (b[i]) begin `CHECK(1, i, [i]) end
    end
    begin
      automatic bit [39:0] b[2][3];
      automatic logic [39:0] l[2][3];
      automatic bit s[2][3];
      automatic logic t[2][3];
      automatic int n[2][3];
      automatic int agreed;
      foreach (b[i, j]) begin `FILL(i * 3 + j, [i][j]) end
      agreed = two(b, l, s, t, n);
      if (agreed !== 1) $fatal(1, "the forms for two indices disagree");
      foreach (b[i, j]) begin `CHECK(2, i * 3 + j, [i][j]) end
    end
    begin
      automatic bit [39:0] b[2][3][2];
      automatic logic [39:0] l[2][3][2];
      automatic bit s[2][3][2];
      automatic logic t[2][3][2];
      automatic int n[2][3][2];
      automatic int agreed;
      foreach (b[i, j, k]) begin `FILL(i * 6 + j * 2 + k, [i][j][k]) end
      agreed = three(b, l, s, t, n);
      if (agreed !== 1) $fatal(1, "the forms for three indices disagree");
      foreach (b[i, j, k]) begin `CHECK(3, i * 6 + j * 2 + k, [i][j][k]) end
    end
    $display("All checks passed");
  end
endmodule

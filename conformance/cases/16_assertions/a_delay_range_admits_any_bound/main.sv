// A cycle delay range `##[m:n]` admits a match of what follows anywhere from m
// to n ticks on, and its maximum may be `$`, a finite but unbounded one;
// `##[*]` is `##[0:$]` and `##[+]` is `##[1:$]` (LRM 16.7). The bounds are
// constants of any size the program states, so a window of 65536 ticks is a
// window like any other. A sequence that begins with a delay begins with an
// implicit tick of `1`.
//
// A cover statement counts each attempt that matches once (LRM 16.14.3). An
// unbounded window that has not met its match when the run ends holds only
// where the sequence is weak (Annex F.5.3.1, LRM 16.12.2).
module Top;
  logic clk = 0;
  logic a = 0;
  logic b = 0;
  logic c = 0;

  always #5 clk = ~clk;

  // Ticks k = 0..11 land at 10k + 5, and each value is written at 10k, so the
  // tick reads it sampled.
  localparam logic [0:11] A = 12'b010000100000;
  localparam logic [0:11] B = 12'b000010000100;
  localparam logic [0:11] C = 12'b000000000010;

  initial begin
    for (int k = 0; k < 12; k++) begin
      a = A[k];
      b = B[k];
      c = C[k];
      #10;
    end
  end

  initial #120 $finish;

  int unbounded = 0, far_lower = 0, star = 0, plus = 0, wide = 0;
  int weak_pass = 0, weak_fail = 0, strong_pass = 0, strong_fail = 0;

  c_unbounded: cover property (@(posedge clk) a ##[1:$] b) unbounded++;
  c_far_lower: cover property (@(posedge clk) a ##[4:$] b) far_lower++;
  c_star: cover property (@(posedge clk) b ##[*] b) star++;
  c_plus: cover property (@(posedge clk) a ##[+] a) plus++;
  c_wide: cover property (@(posedge clk) a ##[1:65536] c) wide++;

  a_weak: assert property (@(posedge clk) c |-> ##[1:$] a)
      weak_pass++;
    else
      weak_fail++;
  a_strong: assert property (@(posedge clk) c |-> strong(##[1:$] a))
      strong_pass++;
    else
      strong_fail++;

  function automatic void check(string name, int got, int want);
    if (got !== want)
      $fatal(1, "%s was covered %0d times, expected %0d", name, got, want);
  endfunction

  final begin
    // `a` holds at k = 1 and 6, `b` at k = 4 and 9, `c` at k = 10.
    check("a ##[1:$] b", unbounded, 2);
    // Only the attempt at 1 reaches a `b` four or more ticks on, at 9.
    check("a ##[4:$] b", far_lower, 1);
    // `##[*]` admits zero ticks, so each `b` matches with itself.
    check("b ##[*] b", star, 2);
    // `##[+]` needs a later `a`, which only the attempt at 1 has.
    check("a ##[+] a", plus, 1);
    check("a ##[1:65536] c", wide, 2);
    // The attempt at 10 waits for an `a` that never comes.
    if (weak_pass !== 12 || weak_fail !== 0)
      $fatal(1, "the weak wait held %0d and failed %0d times, expected 12 and 0",
             weak_pass, weak_fail);
    if (strong_pass !== 11 || strong_fail !== 1)
      $fatal(1,
             "the strong wait held %0d and failed %0d times, expected 11 and 1",
             strong_pass, strong_fail);
    $display("All checks passed");
  end
endmodule

// Every operator gives the value its definition gives, whatever the widths and
// signs of its operands and of what its result is assigned to (LRM 11.4, 11.6,
// 11.8), and so does every function of a vector's bits (LRM 20.8.1, 20.9). The
// definitions are written beside this file one position at a time, so that what
// is expected of an operator on wide values does not come from that operator. A
// value of any width also says how often a loop repeats (LRM 12.7.2) and how
// many elements an array is made with (LRM 7.5.1).
//
// Widths stand on each side of 32, 64 and 128, with narrower ones and one past
// them. Operands are of one width and of two, two- and four-state, signed and
// unsigned, and what a result is assigned to is narrower, as wide and wider.
//
// LRM 11.8.4 has a nonlogical operation on a signed value holding an x or a z
// give x in every position. An operator whose own clause says what such a digit
// does, as 11.4.5 does for case equality and 11.4.8 for the bitwise operators,
// is held to that clause, whatever the sign.
import Definition::*;

module Operators #(
    parameter int ID = 0,
    parameter type A = logic,
    parameter bit A_SIGNED = 0,
    parameter type B = logic,
    parameter bit B_SIGNED = 0,
    parameter type R = logic
);
  localparam int WA = $bits(A);
  localparam int WB = $bits(B);
  localparam int WR = $bits(R);
  // The width two operands settle between them, the one they settle with the
  // target of an assignment, and the one the left operand and the target do
  // where the right operand stands apart (LRM Table 11-21).
  localparam int BOTH = WA > WB ? WA : WB;
  localparam int ALL = BOTH > WR ? BOTH : WR;
  localparam int LEFT = WA > WR ? WA : WR;
  localparam bit SIGNED = A_SIGNED && B_SIGNED;
  localparam bit A_FOUR_STATE = $isunknown(A'('x));
  // How much a part-select takes, which is no more than there is.
  localparam int READ = WA < 3 ? WA : 3;
  localparam int WRITTEN = WR < 3 ? WR : 3;

  A a;
  B b;
  R r;
  // The digits the two hold.
  Digits x, y;

  function automatic void gives(string operation, R got, Digits want);
    R held;
    for (int i = 0; i < WR; i++) held[i] = want[i];
    if (got !== held)
      $fatal(1, "%m: %s of %b and %b was %b, expected %b", operation, a, b, got, held);
  endfunction

  function automatic void decides(string operation, logic got, logic want);
    if (got !== want)
      $fatal(1, "%m: %s of %b and %b was %b, expected %b", operation, a, b, got, want);
  endfunction

  function automatic void check_arithmetic();
    Digits p = extended(x, WA, ALL, SIGNED);
    Digits q = extended(y, WB, ALL, SIGNED);
    Digits quotient = unknown(ALL), rest = unknown(ALL);
    bit lost = has_unknown(p, ALL) || has_unknown(q, ALL);
    if (!lost && truth(q, ALL)) begin
      if (SIGNED) divide_signed(p, q, ALL, quotient, rest);
      else divide(p, q, ALL, quotient, rest);
    end
    gives("+", a + b, lost ? unknown(ALL) : sum(p, q, 0, ALL));
    gives("-", a - b, lost ? unknown(ALL) : difference(p, q, ALL));
    gives("*", a * b, lost ? unknown(ALL) : product(p, q, ALL));
    gives("/", a / b, quotient);
    gives("%", a % b, rest);
  endfunction

  function automatic void check_bitwise();
    Digits p = extended(x, WA, ALL, SIGNED);
    Digits q = extended(y, WB, ALL, SIGNED);
    Digits both = 0, either = 0, one_of = 0, alike = 0;
    logic chosen = truth(y, WB);
    for (int i = 0; i < ALL; i++) begin
      both[i] = p[i] & q[i];
      either[i] = p[i] | q[i];
      one_of[i] = p[i] ^ q[i];
      alike[i] = p[i] ~^ q[i];
    end
    gives("&", a & b, both);
    gives("|", a | b, either);
    gives("^", a ^ b, one_of);
    gives("~^", a ~^ b, alike);
    gives("?:", b ? a : b, chosen === 1'b1 ? p : chosen === 1'b0 ? q : merged(p, q, ALL));
  endfunction

  function automatic void check_comparisons();
    Digits p = extended(x, WA, BOTH, SIGNED);
    Digits q = extended(y, WB, BOTH, SIGNED);
    logic less = 1'bx, more = 1'bx;
    if (!has_unknown(p, BOTH) && !has_unknown(q, BOTH)) begin
      bit signs_differ = SIGNED && p[BOTH-1] != q[BOTH-1];
      less = signs_differ ? p[BOTH-1] : is_less(p, q, BOTH);
      more = signs_differ ? q[BOTH-1] : is_less(q, p, BOTH);
    end
    decides("<", a < b, less);
    decides(">", a > b, more);
    decides("<=", a <= b, ~more);
    decides(">=", a >= b, ~less);
    decides("==", a == b, equal(p, q, BOTH, 0));
    decides("!=", a != b, ~equal(p, q, BOTH, 0));
    decides("===", a === b, identical(p, q, BOTH));
    decides("!==", a !== b, !identical(p, q, BOTH));
    decides("==?", a ==? b, equal(p, q, BOTH, 1));
    decides("!=?", a !=? b, ~equal(p, q, BOTH, 1));
    decides("inside", a inside {b}, equal(p, q, BOTH, 1));
  endfunction

  function automatic void check_joins();
    logic [WA+WB-1:0] joined = {a, b};
    logic [3*WA-1:0] repeated = {3{a}};
    for (int i = 0; i < WA + WB; i++) decides("{}", joined[i], i < WB ? y[i] : x[i-WB]);
    for (int i = 0; i < 3 * WA; i++) decides("{3{}}", repeated[i], x[i%WA]);
  endfunction

  function automatic void check_logical();
    logic p = truth(x, WA);
    logic q = truth(y, WB);
    decides("&&", a && b, p & q);
    decides("||", a || b, p | q);
    decides("->", a -> b, ~p | q);
    decides("<->", a <-> b, p ~^ q);
  endfunction

  function automatic void check_one_operand();
    Digits p = extended(x, WA, LEFT, A_SIGNED);
    logic all = 1, odd = 0, any = truth(x, WA);
    int ones = 0, zeros = 0, exes = 0;
    A bits = {<<{a}};
    A threes = {<<3{a}};
    A words = {<<64{a}};
    for (int i = 0; i < WA; i++) begin
      all = all & x[i];
      odd = odd ^ x[i];
      if (x[i] === 1'b1) ones++;
      if (x[i] === 1'b0) zeros++;
      if (x[i] === 1'bx) exes++;
    end
    gives("assignment", a, p);
    gives("a cast", WR'(a), p);
    gives("~", ~a, complement(p, LEFT));
    gives("unary -", -a, has_unknown(p, LEFT) ? unknown(LEFT) : negated(p, LEFT));
    gives("$signed", $signed(a), extended(x, WA, LEFT, 1));
    gives("$unsigned", $unsigned(a), x);
    decides("&", &a, all);
    decides("~&", ~&a, ~all);
    decides("|", |a, any);
    decides("~|", ~|a, ~any);
    decides("^", ^a, odd);
    decides("~^", ~^a, ~odd);
    decides("!", !a, ~any);
    decides("$countones", $countones(a) === ones, 1);
    decides("$countbits", $countbits(a, 1'b0, 1'bx) === zeros + exes, 1);
    decides("$onehot", $onehot(a), ones == 1);
    decides("$onehot0", $onehot0(a), ones <= 1);
    decides("$isunknown", $isunknown(a), zeros + ones != WA);
    if (!has_unknown(x, WA)) decides("$clog2", $clog2(a) === ceiling_log2(x, WA), 1);
    streams("{<<{}}", bits, blocks_reversed(x, 1, WA));
    streams("{<<3{}}", threes, blocks_reversed(x, 3, WA));
    streams("{<<64{}}", words, blocks_reversed(x, 64, WA));
  endfunction

  function automatic void streams(string operation, A got, Digits want);
    for (int i = 0; i < WA; i++) decides(operation, got[i], want[i]);
  endfunction

  // The number b holds, where it is few enough to do something that often.
  function automatic void check_counts();
    int passes = 0;
    int made[];
    int times = position(y, WB, B_SIGNED);
    if (has_unknown(y, WB) || times < 0 || times > 300) return;
    repeat (b) passes++;
    made = new[b];
    decides("repeat", passes === times, 1);
    decides("new[]", made.size() === times, 1);
  endfunction

  // Operators that move the positions of a value, or name some of them, by the
  // number b holds.
  function automatic void check_positions();
    Digits p = extended(x, WA, LEFT, A_SIGNED);
    bit lost = has_unknown(y, WB);
    int by = position(y, WB, 0);
    int at = position(y, WB, B_SIGNED);
    logic fill = A_SIGNED ? p[LEFT-1] : 1'b0;
    logic [READ-1:0] up, down;
    for (int i = 0; i < READ; i++) begin
      int above = at + i;
      int below = at + i - READ + 1;
      up[i] = !lost && above >= 0 && above < WA ? x[above] : 1'bx;
      down[i] = !lost && below >= 0 && below < WA ? x[below] : 1'bx;
    end
    gives("<<", a << b, lost ? unknown(LEFT) : moved_up(p, by, LEFT));
    gives("<<<", a <<< b, lost ? unknown(LEFT) : moved_up(p, by, LEFT));
    gives(">>", a >> b, lost ? unknown(LEFT) : moved_down(p, by, 0, LEFT));
    gives(">>>", a >>> b, lost ? unknown(LEFT) : moved_down(p, by, fill, LEFT));
    gives("**", a ** b, lost || has_unknown(p, LEFT) ? unknown(LEFT)
                                                     : power(p, LEFT, A_SIGNED, y, WB, B_SIGNED));
    // LRM 11.5.1 says what a bit of a two-state value reads as where there is
    // none, and does not say it of a part.
    decides("[]", a[b], A_FOUR_STATE ? up[0] : bit'(up[0]));
    if (A_FOUR_STATE || !$isunknown({up, down})) begin
      decides("+:", a[b+:READ] === up, 1);
      decides("-:", a[b-:READ] === down, 1);
    end
    r = '1;
    r[b+:WRITTEN] = '0;
    for (int i = 0; i < WR; i++) begin
      decides("a write to +:", r[i], lost || i < at || i >= at + WRITTEN);
    end
  endfunction

  function automatic void set_a(int which);
    Digits v = pattern(which, WA);
    for (int i = 0; i < WA; i++) a[i] = v[i];
    x = 0;
    for (int i = 0; i < WA; i++) x[i] = a[i];
  endfunction

  function automatic void set_b(Digits v);
    for (int i = 0; i < WB; i++) b[i] = v[i];
    y = 0;
    for (int i = 0; i < WB; i++) y[i] = b[i];
  endfunction

  initial begin
    static int near[10] = '{1, 2, WA / 2, WA - 1, WA, WA + 1, LEFT, 32, 64, 128};
    for (int i = 0; i < PATTERNS; i += 1 + i / KNOWN_PATTERNS) begin
      set_a(i);
      check_one_operand();
      for (int j = i % 2; j < PATTERNS; j += 2 + j / KNOWN_PATTERNS) begin
        set_b(pattern(j, WB));
        check_arithmetic();
        check_bitwise();
        check_comparisons();
        check_logical();
        check_joins();
        check_positions();
      end
      foreach (near[j]) begin
        set_b(near[j]);
        check_positions();
        check_counts();
      end
    end
    Top.checked[ID] = 1;
  end
endmodule

module Top;
  localparam int COUNT = 10;
  localparam int WIDTHS[COUNT] = '{1, 8, 32, 33, 63, 64, 65, 128, 129, MOST};
  bit [2*COUNT-1:0] checked = 0;

  for (genvar i = 0; i < COUNT; i++) begin : each
    localparam int W = WIDTHS[i];
    // The width after this one, and one far from it.
    localparam int NEXT = WIDTHS[(i+1)%COUNT];
    localparam int FAR = WIDTHS[(i+4)%COUNT];
    typedef logic signed [W-1:0] SignedLogic;
    typedef bit signed [W-1:0] SignedBits;
    Operators #(2 * i, SignedLogic, 1, SignedLogic, 1, logic [NEXT-1:0]) alike ();
    if (i % 3 == 0) begin : both_signed
      Operators #(2 * i + 1, SignedBits, 1, bit signed [NEXT-1:0], 1, logic [FAR-1:0]) pair ();
    end else if (i % 3 == 1) begin : one_signed
      Operators #(2 * i + 1, logic [W-1:0], 0, bit signed [FAR-1:0], 1, logic [NEXT-1:0]) pair ();
    end else begin : neither_signed
      Operators #(2 * i + 1, bit [W-1:0], 0, logic [FAR-1:0], 0, bit [W-1:0]) pair ();
    end
  end

  final begin
    if (checked !== '1) $fatal(1, "the instances checked were %b", checked);
    $display("All checks passed");
  end
endmodule

// An expression in a constraint is an ordinary expression (LRM 18.3): its
// operands are sized and signed by the rules of clause 11, and each operator
// gives the value it gives anywhere else. Each output below is a random
// variable that a constraint makes equal to one form over random variables
// the call fixes, so the only answer the call can take is that form's value:
// a conversion extending by the operand's sign only where the context is
// signed (LRM 11.8.2), a size cast (LRM 6.24.1), integer power with a
// negative exponent over a signed and an unsigned base (LRM 11.4.3), negation
// and division and remainder, shifts (LRM 11.4.10), relational operators,
// bitwise equivalence, reductions and their inverses, logical
// operators with implication and equivalence, a condition of `&&&` (LRM
// 12.6), conditional operators nested (LRM 11.4.11), concatenation and
// replication of any count (LRM 11.4.12), positional, keyed, default and
// replicated assignment patterns of a packed structure and of a packed array
// (LRM 10.9), part-selects at a fixed and at a variable position (LRM 11.5.1), a
// member of a packed structure, `inside` (LRM 11.4.13) over a range open on
// one side, an absolute tolerance range around a random center whose real
// tolerance is truncated, and an array's elements, and the system functions
// $countbits, its control bits constant, state or random, and $clog2 (LRM 20.9,
// 20.8.1), some forms mixing a state variable in. A streaming concatenation (LRM
// 11.4.14) is read through a bit-stream cast in a select's index, where the
// call has to find the random variables whose stream names the one bit that is
// set: the stream keeps its operands' order, reverses bits, or reverses blocks
// of a slice size, the last block short where the slice size does not divide
// the stream and the stream as it is where the slice is wider, and a stream may
// stand inside another.
typedef struct packed {
  bit [1:0] hi;
  bit [1:0] lo;
} pair_t;

typedef bit [3:0][1:0] quad_t;
typedef bit [7:0] octet_t;

class Forms;
  rand bit [3:0] a, b;
  rand bit signed [3:0] s;
  rand int base, minus_one, e;
  rand pair_t p;
  bit [3:0] held = 4'd3;
  bit [3:0] picks[3] = '{1, 11, 5};
  bit [255:0] marks = 256'b1 << 109;

  rand bit [3:0] positional, keyed, defaulted, inverted, conditional, mixed;
  rand bit [3:0] quotient, remainder, stream_hi, stream_lo, nested_u, nested_e;
  rand bit [7:0] joined, replicated, unsigned_sum, sized, shifted_left, sliced;
  rand bit [7:0] short_block, whole_block;
  rand bit [3:0] kept_hi, kept_lo;
  rand bit [3:0] all_ones, unsigned_power, minus, equal_bits, series;
  rand bit implied, either, negated;
  rand bit [2:0] reduced;
  rand quad_t repeated;
  rand bit [199:0] wide;
  rand bit signed [7:0] signed_sum;
  rand bit signed [3:0] shifted;
  rand int power, power_of_minus_one, ones, log2, chained;
  rand int like_state, like_random, like_either;
  rand bit [1:0] chosen_control;
  rand bit parity, logical, member_of, equivalent, in_array, near_center;
  rand bit [1:0] fixed_part, variable_part, member, ordered, open_side;
  rand quad_t indexed, filled;

  constraint inputs {
    a == 4'b1011;
    b == 4'b0110;
    s == -3;
    base == 3;
    minus_one == -1;
    e == -1;
    p == 4'b1001;
    all_ones == 4'b1111;
  }

  constraint forms {
    positional == pair_t'{a[1:0], b[1:0]};
    keyed == pair_t'{hi: b[1:0], lo: a[1:0]};
    defaulted == pair_t'{default: a[0]};
    joined == {a, b};
    replicated == {2{a}};
    unsigned_sum == s + 8'd0;
    signed_sum == s + 8'sd0;
    sized == 8'(s);
    power == base ** e;
    power_of_minus_one == minus_one ** e;
    unsigned_power == all_ones ** e;
    shifted == s >>> 1;
    inverted == ~a;
    minus == -a;
    equal_bits == (a ~^ b);
    parity == ^a;
    reduced == {~&a, ~|a, ~^a};
    logical == (a != 0 && b > 7);
    either == (a == 0 || b == 6);
    negated == !a;
    implied == ((a > b) -> (b > 7));
    series == (a > b &&& b > 5 ? 4'd9 : 4'd2);
    conditional == (a > b ? a - b : b - a);
    fixed_part == a[2:1];
    variable_part == a[b[1:0] +: 2];
    member == p.hi;
    member_of == (a inside {[10:12], 3});
    ones == $countbits(a, 1'b1);
    like_state == $countbits(a, held);
    like_random == $countbits(a, b);
    like_either == $countbits(a, b, held, 1'b1);
    $countbits(a, chosen_control) == 1;
    log2 == $clog2(b);
    mixed == held + a;
    quotient == b / 4'd4;
    remainder == a % 4'd4;
    shifted_left == a << 2;
    ordered == {a >= b, a <= b};
    equivalent == ((a > b) <-> (b < 7));
    chained == (a < b ? 0 : a == 11 ? 2 : 3);
    wide == {200{a[0]}};
    indexed == quad_t'{0: b[1:0], 2: a[1:0], default: 2'b01};
    filled == quad_t'{default: b[1:0]};
    repeated == quad_t'{2{a[1:0], b[1:0]}};
    open_side == {a inside {[$:10]}, b inside {[$:10]}};
    near_center == (a inside {[b + 4'd7 +/- 1.9]});
    in_array == (a inside {picks});
  }

  constraint streams {
    marks[octet_t'({<<{stream_hi, stream_lo}})] == 1;
    marks[octet_t'({<<2{sliced}})] == 1;
    marks[octet_t'({<<3{short_block}})] == 1;
    marks[octet_t'({<<16{whole_block}})] == 1;
    marks[octet_t'({>>{kept_hi, kept_lo}})] == 1;
    marks[octet_t'({<<4{{<<{nested_u}}, nested_e}})] == 1;
  }
endclass

module Top;
  initial begin
    static Forms f = new;

    f.positional = 0;
    f.keyed = 0;
    f.defaulted = 0;
    f.joined = 0;
    f.replicated = 0;
    f.unsigned_sum = 0;
    f.signed_sum = 0;
    f.sized = 0;
    f.power = 7;
    f.power_of_minus_one = 7;
    f.shifted = 0;
    f.inverted = 0;
    f.parity = 0;
    f.logical = 1;
    f.conditional = 0;
    f.fixed_part = 0;
    f.variable_part = 0;
    f.member = 0;
    f.member_of = 0;
    f.ones = 0;
    f.log2 = 0;
    f.mixed = 0;

    if (f.randomize() !== 1) $fatal(1, "randomize() failed");

    if (f.positional !== 4'b1110)
      $fatal(1, "positional pattern was %b, expected 1110", f.positional);
    if (f.keyed !== 4'b1011)
      $fatal(1, "keyed pattern was %b, expected 1011", f.keyed);
    if (f.defaulted !== 4'b0101)
      $fatal(1, "default pattern was %b, expected 0101", f.defaulted);
    if (f.joined !== 8'hB6)
      $fatal(1, "concatenation was %h, expected b6", f.joined);
    if (f.replicated !== 8'hBB)
      $fatal(1, "replication was %h, expected bb", f.replicated);
    if (f.unsigned_sum !== 8'd13)
      $fatal(1, "signed operand in an unsigned sum was %0d, expected 13",
             f.unsigned_sum);
    if (f.signed_sum !== -8'sd3)
      $fatal(1, "signed sum was %0d, expected -3", f.signed_sum);
    if (f.sized !== 8'hFD)
      $fatal(1, "size cast of a signed value was %h, expected fd", f.sized);
    if (f.power !== 0)
      $fatal(1, "3 ** -1 was %0d, expected 0", f.power);
    if (f.power_of_minus_one !== -1)
      $fatal(1, "-1 ** -1 was %0d, expected -1", f.power_of_minus_one);
    if (f.shifted !== -4'sd2)
      $fatal(1, "-3 >>> 1 was %0d, expected -2", f.shifted);
    if (f.inverted !== 4'b0100)
      $fatal(1, "~a was %b, expected 0100", f.inverted);
    if (f.parity !== 1'b1)
      $fatal(1, "^a was %b, expected 1", f.parity);
    if (f.logical !== 1'b0)
      $fatal(1, "a != 0 && b > 7 was %b, expected 0", f.logical);
    if (f.conditional !== 4'd5)
      $fatal(1, "conditional was %0d, expected 5", f.conditional);
    if (f.fixed_part !== 2'b01)
      $fatal(1, "a[2:1] was %b, expected 01", f.fixed_part);
    if (f.variable_part !== 2'b10)
      $fatal(1, "a[b[1:0] +: 2] was %b, expected 10", f.variable_part);
    if (f.member !== 2'b10)
      $fatal(1, "p.hi was %b, expected 10", f.member);
    if (f.member_of !== 1'b1)
      $fatal(1, "a inside {[10:12], 3} was %b, expected 1", f.member_of);
    if (f.ones !== 3)
      $fatal(1, "$countbits(a, 1) was %0d, expected 3", f.ones);
    if (f.like_state !== 3)
      $fatal(1, "$countbits(a, held) was %0d, expected 3", f.like_state);
    if (f.like_random !== 1)
      $fatal(1, "$countbits(a, b) was %0d, expected 1", f.like_random);
    if (f.like_either !== 4)
      $fatal(1, "$countbits(a, b, held, 1) was %0d, expected 4", f.like_either);
    if (f.chosen_control[0] !== 1'b0)
      $fatal(1, "the control counting one bit of a was %b, expected bit 0 clear",
             f.chosen_control);
    if (f.log2 !== 3)
      $fatal(1, "$clog2(b) was %0d, expected 3", f.log2);
    if (f.mixed !== 4'd14)
      $fatal(1, "held + a was %0d, expected 14", f.mixed);
    if (f.quotient !== 4'd1)
      $fatal(1, "b / 4 was %0d, expected 1", f.quotient);
    if (f.remainder !== 4'd3)
      $fatal(1, "a %% 4 was %0d, expected 3", f.remainder);
    if (f.shifted_left !== 8'h2C)
      $fatal(1, "a << 2 was %h, expected 2c", f.shifted_left);
    if (f.ordered !== 2'b10)
      $fatal(1, "{a >= b, a <= b} was %b, expected 10", f.ordered);
    if (f.equivalent !== 1'b1)
      $fatal(1, "(a > b) <-> (b < 7) was %b, expected 1", f.equivalent);
    if (f.chained !== 2)
      $fatal(1, "nested conditional was %0d, expected 2", f.chained);
    if (f.wide !== '1)
      $fatal(1, "{200{a[0]}} was %h, expected all ones", f.wide);
    if (f.indexed !== 8'b01110110)
      $fatal(1, "keyed array pattern was %b, expected 01110110", f.indexed);
    if (f.filled !== 8'b10101010)
      $fatal(1, "default array pattern was %b, expected 10101010", f.filled);
    if (f.open_side !== 2'b01)
      $fatal(1, "inside [$:10] was %b, expected 01", f.open_side);
    if (f.near_center !== 1'b0)
      $fatal(1, "a inside {[b + 7 +/- 1.9]} was %b, expected 0", f.near_center);
    if (f.in_array !== 1'b1)
      $fatal(1, "a inside {picks} was %b, expected 1", f.in_array);
    if (f.unsigned_power !== 4'd0)
      $fatal(1, "4'b1111 ** -1 was %b, expected 0000", f.unsigned_power);
    if (f.minus !== 4'b0101)
      $fatal(1, "-a was %b, expected 0101", f.minus);
    if (f.equal_bits !== 4'b0010)
      $fatal(1, "a ~^ b was %b, expected 0010", f.equal_bits);
    if (f.reduced !== 3'b100)
      $fatal(1, "{~&a, ~|a, ~^a} was %b, expected 100", f.reduced);
    if (f.either !== 1'b1)
      $fatal(1, "a == 0 || b == 6 was %b, expected 1", f.either);
    if (f.negated !== 1'b0)
      $fatal(1, "!a was %b, expected 0", f.negated);
    if (f.implied !== 1'b0)
      $fatal(1, "(a > b) -> (b > 7) was %b, expected 0", f.implied);
    if (f.series !== 4'd9)
      $fatal(1, "a > b &&& b > 5 chose %0d, expected 9", f.series);
    if (f.repeated !== 8'b11101110)
      $fatal(1, "replicated array pattern was %b, expected 11101110",
             f.repeated);
    if (f.stream_hi !== 4'b1011 || f.stream_lo !== 4'b0110)
      $fatal(1, "{<<{hi, lo}} names bit 109 at hi=%b lo=%b, expected 1011 0110",
             f.stream_hi, f.stream_lo);
    if (f.sliced !== 8'b01111001)
      $fatal(1, "{<<2{s}} names bit 109 at s=%b, expected 01111001", f.sliced);
    if (f.short_block !== 8'b01011011)
      $fatal(1, "{<<3{s}} names bit 109 at s=%b, expected 01011011",
             f.short_block);
    if (f.whole_block !== 8'b01101101)
      $fatal(1, "{<<16{s}} names bit 109 at s=%b, expected 01101101",
             f.whole_block);
    if (f.kept_hi !== 4'b0110 || f.kept_lo !== 4'b1101)
      $fatal(1, "{>>{hi, lo}} names bit 109 at hi=%b lo=%b, expected 0110 1101",
             f.kept_hi, f.kept_lo);
    if (f.nested_u !== 4'b1011 || f.nested_e !== 4'b0110)
      $fatal(1, "{<<4{{<<{u}}, e}} names bit 109 at u=%b e=%b, expected 1011 0110",
             f.nested_u, f.nested_e);

    $display("All checks passed");
  end
endmodule

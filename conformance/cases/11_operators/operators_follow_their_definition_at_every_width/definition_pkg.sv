// What each operator answers, worked out one position at a time (LRM 11.4). A
// value is its digits, the first `n` of them its own and every one past those
// clear, so nothing here depends on a width but by counting to it. A power
// alone is stated by another operator, the product it repeats.
package Definition;
  localparam int MOST = 193;

  // One position more than any value has, for what division leaves over.
  typedef logic [MOST:0] Digits;

  // A value of `from` digits at `to` of them (LRM 11.8.2).
  function automatic Digits extended(Digits v, int from, int to, bit is_signed);
    for (int i = from; i < to; i++) v[i] = is_signed ? v[from-1] : 1'b0;
    return v;
  endfunction

  function automatic Digits unknown(int n);
    unknown = 0;
    for (int i = 0; i < n; i++) unknown[i] = 1'bx;
  endfunction

  function automatic bit has_unknown(Digits v, int n);
    for (int i = 0; i < n; i++) if (v[i] !== 1'b0 && v[i] !== 1'b1) return 1;
    return 0;
  endfunction

  function automatic Digits sum(Digits x, Digits y, logic carry, int n);
    sum = 0;
    for (int i = 0; i < n; i++) begin
      sum[i] = x[i] ^ y[i] ^ carry;
      carry = (x[i] & y[i]) | (carry & (x[i] | y[i]));
    end
  endfunction

  function automatic Digits complement(Digits v, int n);
    for (int i = 0; i < n; i++) v[i] = ~v[i];
    return v;
  endfunction

  function automatic Digits negated(Digits v, int n);
    return sum(complement(v, n), 0, 1, n);
  endfunction

  function automatic Digits difference(Digits x, Digits y, int n);
    return sum(x, complement(y, n), 1, n);
  endfunction

  function automatic bit is_less(Digits x, Digits y, int n);
    for (int i = n - 1; i >= 0; i--) if (x[i] !== y[i]) return y[i];
    return 0;
  endfunction

  // Digits moved toward the most significant end by `by`, or away from it
  // with `fill` in the positions they leave (LRM 11.4.10).
  function automatic Digits moved_up(Digits v, int by, int n);
    moved_up = 0;
    for (int i = by; i < n; i++) moved_up[i] = v[i-by];
  endfunction

  function automatic Digits moved_down(Digits v, int by, logic fill, int n);
    moved_down = 0;
    for (int i = 0; i < n; i++) moved_down[i] = by < n - i ? v[i+by] : fill;
  endfunction

  function automatic Digits product(Digits x, Digits y, int n);
    product = 0;
    for (int i = 0; i < n; i++) begin
      if (y[i]) product = sum(product, moved_up(x, i, n), 0, n);
    end
  endfunction

  // Long division of magnitudes, a digit at a time.
  function automatic void divide(
      Digits x, Digits y, int n, output Digits quotient, output Digits rest);
    quotient = 0;
    rest = 0;
    for (int i = n - 1; i >= 0; i--) begin
      rest = moved_up(rest, 1, n + 1);
      rest[0] = x[i];
      if (!is_less(rest, y, n + 1)) begin
        rest = difference(rest, y, n + 1);
        quotient[i] = 1;
      end
    end
  endfunction

  // The quotient truncated toward zero, and what it leaves, which takes the
  // sign of the first operand (LRM 11.4.3).
  function automatic void divide_signed(
      Digits x, Digits y, int n, output Digits quotient, output Digits rest);
    bit x_negative = x[n-1];
    bit y_negative = y[n-1];
    divide(x_negative ? negated(x, n) : x, y_negative ? negated(y, n) : y, n, quotient, rest);
    if (x_negative != y_negative) quotient = negated(quotient, n);
    if (x_negative) rest = negated(rest, n);
  endfunction

  // The number `v` holds, kept to a bound that no position of a value nears.
  function automatic int position(Digits v, int n, bit is_signed);
    localparam int KEPT = 20;
    localparam int BOUND = 1 << KEPT;
    logic sign = is_signed && v[n-1];
    for (int i = KEPT; i < n; i++) if (v[i] !== sign) return sign ? -BOUND : BOUND;
    v = extended(v, n, KEPT, is_signed);
    position = sign ? -BOUND : 0;
    for (int i = 0; i < KEPT; i++) if (v[i]) position += 1 << i;
  endfunction

  // Whether a value is true, which is the truth a logical operator reads and
  // what reducing the value by OR answers (LRM 11.4.7, 11.4.9).
  function automatic logic truth(Digits v, int n);
    truth = 0;
    for (int i = 0; i < n; i++) truth = truth | v[i];
  endfunction

  // Equal, unequal or undecided. A position `y` holds no known digit at is
  // passed over where such a digit is a wildcard (LRM 11.4.5, 11.4.6).
  function automatic logic equal(Digits x, Digits y, int n, bit wildcards);
    equal = 1;
    for (int i = 0; i < n; i++) begin
      if (!(wildcards && $isunknown(y[i]))) equal = equal & (x[i] ~^ y[i]);
    end
  endfunction

  function automatic bit identical(Digits x, Digits y, int n);
    for (int i = 0; i < n; i++) if (x[i] !== y[i]) return 0;
    return 1;
  endfunction

  // LRM Table 11-4. A power is a product repeated, so it is stated by the
  // product, each digit of the exponent doubling how often.
  function automatic Digits power(
      Digits x, int n, bit x_signed, Digits y, int y_width, bit y_signed);
    Digits one = 1;
    bit negative = y_signed && y[y_width-1];
    if (!truth(y, y_width)) return one;
    if (negative && !truth(x, n)) return unknown(n);
    if (identical(x, one, n)) return one;
    if (x_signed && identical(x, complement(0, n), n)) return y[0] ? x : one;
    if (negative) return 0;
    power = 1;
    for (int i = y_width - 1; i >= 0; i--) begin
      power = extended(power * power, n, MOST + 1, 0);
      if (y[i]) power = extended(power * x, n, MOST + 1, 0);
    end
  endfunction

  // What an unknown condition makes of the two it chooses between (LRM Table
  // 11-20).
  function automatic Digits merged(Digits x, Digits y, int n);
    merged = 0;
    for (int i = 0; i < n; i++) begin
      merged[i] = x[i] === y[i] && !$isunknown(x[i]) ? x[i] : 1'bx;
    end
  endfunction

  // Blocks of `size` digits taken from the least significant end and put in the
  // opposite order, the last of them as short as it comes (LRM 11.4.14.2).
  function automatic Digits blocks_reversed(Digits v, int size, int n);
    blocks_reversed = 0;
    for (int i = 0; i < n; i++) begin
      int block_end = (i / size + 1) * size;
      blocks_reversed[(block_end<n?n-block_end : 0)+i%size] = v[i];
    end
  endfunction

  // How many digits it takes to tell `v` values apart (LRM 20.8.1).
  function automatic int ceiling_log2(Digits v, int n);
    bit seen = 0;
    ceiling_log2 = 0;
    for (int i = 0; i < n; i++) begin
      if (v[i]) begin
        ceiling_log2 = seen ? i + 1 : i;
        seen = 1;
      end
    end
  endfunction

  // A value of `n` digits: known ones that a carry or a borrow runs through, or
  // that are the least or the greatest there is, and then the same with a z in
  // the first position or midway, with an x where a sign is, and with a z there
  // over an x in every fifth position.
  localparam int KNOWN_PATTERNS = 9;
  localparam int PATTERNS = 4 * KNOWN_PATTERNS;
  function automatic Digits pattern(int which, int n);
    pattern = 0;
    for (int i = 0; i < n; i++) begin
      case (which % KNOWN_PATTERNS)
        0: pattern[i] = 0;
        1: pattern[i] = i == 0;
        2: pattern[i] = 1;
        3: pattern[i] = i == n - 1;
        4: pattern[i] = i != n - 1;
        5: pattern[i] = i % 3 == 0;
        6: pattern[i] = i % 5 != 1;
        7: pattern[i] = i < (n + 1) / 2;
        8: pattern[i] = i >= n / 2;
      endcase
    end
    case (which / KNOWN_PATTERNS)
      1: pattern[which%2==0?0:n/2] = 1'bz;
      2: pattern[n-1] = 1'bx;
      3: begin
        for (int i = 1; i < n; i += 5) pattern[i] = 1'bx;
        pattern[n-1] = 1'bz;
      end
    endcase
  endfunction
endpackage

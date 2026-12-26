// A constraint may divide by a value the call chooses, and means what the
// operators mean elsewhere (LRM 18.3): a quotient truncates toward zero and a
// remainder takes the sign of the first operand (LRM 11.4.3). A divisor is a
// power of two by how it is written, or because another constraint lists what
// it may be, and one that is no power of two divides the same way.
module Top;
  typedef enum bit [7:0] {ONE = 1, TWO = 2, FOUR = 4, EIGHT = 8} beat_e;

  class Address;
    rand bit [2:0] size;
    rand bit [3:0] count;
    rand beat_e beat;
    rand bit is_far;
    rand bit [63:0] shifted, powered, chosen, listed, named;
    rand bit [127:0] wide;
    bit [63:0] base;
    constraint near {
      shifted inside {[base:base + 4095]};
      powered inside {[base:base + 4095]};
      chosen inside {[base:base + 4095]};
      listed inside {[base:base + 4095]};
      named inside {[base:base + 4095]};
      wide inside {[128'(base) << 32:(128'(base) << 32) + 4095]};
      count inside {1, 2, 4, 8};
    }
    // Each divisor is then as likely as any other (LRM 18.5.9).
    constraint first {
      solve size, count, beat, is_far before
          shifted, powered, chosen, listed, named, wide;
    }
    constraint aligned {
      shifted % (64'd1 << size) == 0;
      (powered / (64'd2 ** size)) % 2 == 1;
      chosen % (is_far ? 64'd32 : 64'd4) == 3;
      listed % count == count - 1;
      named % beat == 0;
      wide / (128'd1 << size) % 4 == 2;
    }
    function bit holds();
      bit [63:0] step;
      step = 1;
      repeat (size) step = step + step;
      return shifted - (shifted / step) * step == 0 &&
          (powered / step) - ((powered / step) / 2) * 2 == 1 &&
          chosen[1:0] == 3 && (!is_far || chosen[4:0] == 3) &&
          (count == 1 || count == 2 || count == 4 || count == 8) &&
          listed - (listed / count) * count == count - 1 &&
          named - (named / beat) * beat == 0 &&
          (wide / step) - ((wide / step) / 4) * 4 == 2;
    endfunction
  endclass

  class Uneven;
    rand bit [1:0] size;
    rand bit [3:0] count;
    rand bit [15:0] shifted, listed;
    constraint divided {
      shifted % (16'd3 << size) == 1;
      count inside {2, 6, 8};
      listed / count == 9;
    }
  endclass

  class Offset;
    rand bit [2:0] size;
    rand int dividend, quotient, remainder;
    rand int by_least_quotient, by_least_remainder;
    constraint near { dividend inside {[-40:40]}; }
    constraint divided {
      quotient == dividend / (1 << size);
      remainder == dividend % (1 << size);
      by_least_quotient == dividend / 32'sh8000_0000;
      by_least_remainder == dividend % 32'sh8000_0000;
    }
  endclass

  bit [7:0] sizes_seen;
  bit [3:0] counts_seen;
  bit below_seen, above_seen;

  initial begin
    static Address address = new;
    static Uneven uneven = new;
    static Offset offset = new;
    for (int n = 0; n < 200; n++) begin
      address.base = 64'h12_3456_7000 + 64'h1041 * n;
      if (address.randomize() != 1) $fatal(1, "call %0d has a solution", n);
      if (!address.holds())
        $fatal(1, "size %0d count %0d beat %0d: %h %h %h %h %h %h",
               address.size, address.count, address.beat, address.shifted,
               address.powered, address.chosen, address.listed, address.named,
               address.wide);
      sizes_seen[address.size] = 1;
      counts_seen[$clog2(address.count)] = 1;
    end
    // Each is due far more often than once in the calls made.
    if (sizes_seen !== '1) $fatal(1, "sizes seen %b", sizes_seen);
    if (counts_seen !== '1) $fatal(1, "counts seen %b", counts_seen);

    for (int n = 0; n < 50; n++) begin
      int step;
      if (uneven.randomize() != 1) $fatal(1, "call %0d has a solution", n);
      step = 3;
      repeat (uneven.size) step = step + step;
      if (uneven.shifted - (uneven.shifted / step) * step != 1)
        $fatal(1, "%0d by %0d", uneven.shifted, step);
      if (!(uneven.count == 2 || uneven.count == 6 || uneven.count == 8) ||
          uneven.listed < 9 * uneven.count ||
          uneven.listed >= 10 * uneven.count)
        $fatal(1, "%0d by %0d", uneven.listed, uneven.count);
    end

    for (int n = 0; n < 200; n++) begin
      int step;
      int magnitude;
      if (offset.randomize() != 1) $fatal(1, "call %0d has a solution", n);
      step = 1;
      repeat (offset.size) step = step + step;
      magnitude = offset.dividend < 0 ? -offset.remainder : offset.remainder;
      if (offset.quotient * step + offset.remainder != offset.dividend ||
          magnitude < 0 || magnitude >= step)
        $fatal(1, "%0d by %0d is %0d and %0d", offset.dividend, step,
               offset.quotient, offset.remainder);
      if (offset.by_least_quotient !== 0 ||
          offset.by_least_remainder !== offset.dividend)
        $fatal(1, "%0d by the least number is %0d and %0d", offset.dividend,
               offset.by_least_quotient, offset.by_least_remainder);
      if (offset.remainder < 0) below_seen = 1;
      if (offset.remainder > 0) above_seen = 1;
    end
    if (!below_seen || !above_seen)
      $fatal(1, "remainders of one sign alone were seen");
    $display("All checks passed");
  end
endmodule

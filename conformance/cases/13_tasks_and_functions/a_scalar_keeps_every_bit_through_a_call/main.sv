// An input argument is copied into the subroutine and a result, an output or an
// inout is copied out of it (LRM 13.5.1, 13.4.1), and a copy between two of one
// type keeps the whole value, x and z included (LRM 6.3.1). That holds of every
// integral width, signed or not, of two states or four, of the real types, and
// of a class handle, one argument or many of differing types, whichever way the
// subroutine is reached -- a function or a task of the module, another
// module's, a package's, a class's static or virtual method, one called through
// a parent's handle or an interface class -- and a formal is the subroutine's
// own to write (LRM 13.5.1).
package lib;
  function automatic logic [64:0] inverted(logic [64:0] v);
    return ~v;
  endfunction

  virtual class Turner;
    pure virtual function logic [70:0] turned(logic [70:0] v, bit whether);
  endclass

  class Remote extends Turner;
    virtual function logic [70:0] turned(logic [70:0] v, bit whether);
      return whether ? {v[0], v[70:1]} : v;
    endfunction
    static function shortreal twice(shortreal v);
      return v * 2.0;
    endfunction
  endclass
endpackage

interface class Swaps;
  pure virtual function logic [15:0] swapped(logic [15:0] v, byte other);
endclass

module Leaf;
  logic [7:0] state = 8'bxxxx0101;
  function automatic logic [7:0] masked(logic [7:0] mask);
    return state & mask;
  endfunction
endmodule

module Top;
  import lib::*;

  Leaf leaf ();

  class Local extends Turner implements Swaps;
    int kept;
    virtual function logic [70:0] turned(logic [70:0] v, bit whether);
      return whether ? ~v : v;
    endfunction
    virtual function logic [15:0] swapped(logic [15:0] v, byte other);
      return {v[7:0], v[15:8]} ^ 16'(other);
    endfunction
    virtual task later(input logic [3:0] v, output logic [3:0] result);
      #1 result = ~v;
    endtask
  endclass

  function automatic bit same_bit(bit v); return v; endfunction
  function automatic logic same_logic(logic v); return v; endfunction
  function automatic logic [2:0] same_3(logic [2:0] v); return v; endfunction
  function automatic byte same_byte(byte v); return v; endfunction
  function automatic logic signed [15:0] halved_16(logic signed [15:0] v);
    return v >>> 1;
  endfunction
  function automatic bit [16:0] inverted_17(bit [16:0] v); return ~v; endfunction
  function automatic integer same_integer(integer v); return v; endfunction
  function automatic longint negated(longint v); return -v; endfunction
  function automatic logic [63:0] same_64(logic [63:0] v); return v; endfunction
  function automatic bit [64:0] doubled_65(bit [64:0] v); return v << 1; endfunction
  function automatic bit [127:0] inverted_128(bit [127:0] v); return ~v; endfunction
  function automatic logic [127:0] same_128(logic [127:0] v); return v; endfunction
  function automatic bit [128:0] inverted_129(bit [128:0] v); return ~v; endfunction
  function automatic logic [200:0] same_201(logic [200:0] v); return v; endfunction
  function automatic real same_real(real v); return v; endfunction
  function automatic shortreal same_shortreal(shortreal v); return v; endfunction
  function automatic Local same_handle(Local v); return v; endfunction

  function automatic bit all_arrived(
      byte a, logic [9:0] b, real c, string d, logic [70:0] e, bit f, longint g,
      shortreal h, logic [199:0] i, int j, Local k);
    return a === -8'sd3 && b === 10'b1x0z && c == 2.25 && d == "mid" &&
        e === {1'b1, 70'hx} && f === 1'b1 && g === -64'sd77 && h == 0.125 &&
        i === {8'hzz, 192'h7} && j === 12 && k != null && k.kept === 41;
  endfunction

  function automatic int written_formal(int v);
    v += 5;
    v[0] = 1'b1;
    return v;
  endfunction

  function automatic int fibonacci(int n);
    return n < 2 ? n : fibonacci(n - 1) + fibonacci(n - 2);
  endfunction

  function automatic void out_of(
      input logic [5:0] a, output logic [5:0] b, inout int c,
      ref logic [70:0] d);
    b = a;
    c = c * 3;
    d[3:0] = 4'bx0z1;
  endfunction

  task automatic waited(
      input logic [70:0] a, input real r, output logic [70:0] b,
      output real s);
    #1 b = ~a;
    #1 s = r + 0.25;
  endtask

  task automatic waited_twice(input shortint a, output shortint b);
    logic [70:0] inner;
    real quarter;
    waited(71'(a), real'(a), inner, quarter);
    b = shortint'(quarter * 4.0) + shortint'(inner[3:0]);
  endtask

  initial begin
    automatic Local own = new;
    automatic Turner parent = own;
    automatic Swaps swaps = own;
    automatic Remote remote = new;
    automatic logic [5:0] six = '0;
    automatic int number = 7;
    automatic logic [70:0] wide = '1;
    automatic real fraction = 0.0;
    automatic shortint short_one = 0;
    automatic logic [3:0] four = '0;

    own.kept = 41;
    if (same_bit(1'b1) !== 1'b1) $fatal(1, "a bit was lost");
    if (same_logic(1'bz) !== 1'bz) $fatal(1, "a z was lost");
    if (same_3(3'b1xz) !== 3'b1xz) $fatal(1, "got %b", same_3(3'b1xz));
    if (same_byte(-8'sd2) !== -8'sd2) $fatal(1, "got %0d", same_byte(-8'sd2));
    if (halved_16(-16'sd8) !== -16'sd4)
      $fatal(1, "got %0d", halved_16(-16'sd8));
    if (inverted_17(17'h1) !== 17'h1fffe)
      $fatal(1, "got %h", inverted_17(17'h1));
    if (same_integer(32'hx) !== 32'hx)
      $fatal(1, "got %b", same_integer(32'hx));
    if (negated(64'sd9) !== -64'sd9) $fatal(1, "got %0d", negated(64'sd9));
    if (same_64({1'bz, 62'h5, 1'bx}) !== {1'bz, 62'h5, 1'bx})
      $fatal(1, "got %b", same_64({1'bz, 62'h5, 1'bx}));
    if (doubled_65({2'b11, 63'h1}) !== {1'b1, 64'h2})
      $fatal(1, "got %h", doubled_65({2'b11, 63'h1}));
    if (inverted_128(128'h1) !== {{127{1'b1}}, 1'b0})
      $fatal(1, "got %h", inverted_128(128'h1));
    if (same_128({1'bx, 126'h5, 1'bz}) !== {1'bx, 126'h5, 1'bz})
      $fatal(1, "got %b", same_128({1'bx, 126'h5, 1'bz}));
    if (inverted_129(129'h1) !== {{128{1'b1}}, 1'b0})
      $fatal(1, "got %h", inverted_129(129'h1));
    if (same_201({1'bx, 199'h5, 1'bz}) !== {1'bx, 199'h5, 1'bz})
      $fatal(1, "got %b", same_201({1'bx, 199'h5, 1'bz}));
    if (same_real(-1.5) != -1.5) $fatal(1, "got %f", same_real(-1.5));
    if (same_shortreal(0.625) != 0.625)
      $fatal(1, "got %f", same_shortreal(0.625));
    if (same_handle(own) != own || same_handle(null) != null)
      $fatal(1, "a handle was lost");

    if (!all_arrived(-8'sd3, 10'b1x0z, 2.25, "mid", {1'b1, 70'hx}, 1'b1,
                     -64'sd77, 0.125, {8'hzz, 192'h7}, 12, own))
      $fatal(1, "an argument among many was lost");
    if (written_formal(number) !== 13 || number !== 7)
      $fatal(1, "got %0d, leaving %0d", written_formal(number), number);
    if (fibonacci(12) !== 144) $fatal(1, "got %0d", fibonacci(12));

    out_of(6'b1x01z0, six, number, wide);
    if (six !== 6'b1x01z0) $fatal(1, "six was %b", six);
    if (number !== 21) $fatal(1, "number was %0d, expected 21", number);
    if (wide !== {{67{1'b1}}, 4'bx0z1}) $fatal(1, "wide was %b", wide);

    if (parent.turned({1'bx, 70'h3}, 1'b1) !== {1'bx, {68{1'b1}}, 2'b00})
      $fatal(1, "got %b", parent.turned({1'bx, 70'h3}, 1'b1));
    parent = remote;
    if (parent.turned({1'bz, 70'h1}, 1'b1) !== {1'b1, 1'bz, 69'h0})
      $fatal(1, "got %b", parent.turned({1'bz, 70'h1}, 1'b1));
    if (swaps.swapped(16'h12x4, 8'h01) !== 16'hx413)
      $fatal(1, "got %h", swaps.swapped(16'h12x4, 8'h01));
    if (Remote::twice(1.25) != 2.5) $fatal(1, "got %f", Remote::twice(1.25));
    if (inverted({1'bx, 64'h1}) !== {1'bx, {63{1'b1}}, 1'b0})
      $fatal(1, "got %b", inverted({1'bx, 64'h1}));
    if (leaf.masked(8'hf1) !== 8'bxxxx0001)
      $fatal(1, "got %b", leaf.masked(8'hf1));

    waited({1'bx, 70'h0f}, 1.5, wide, fraction);
    if (wide !== {1'bx, {66{1'b1}}, 4'h0}) $fatal(1, "wide was %b", wide);
    if (fraction != 1.75) $fatal(1, "fraction was %f", fraction);
    waited_twice(16'sd6, short_one);
    if (short_one !== 34) $fatal(1, "short_one was %0d", short_one);
    own.later(4'b10xz, four);
    if (four !== 4'b01xx) $fatal(1, "four was %b, expected 01xx", four);

    $display("All checks passed");
    $finish;
  end
endmodule

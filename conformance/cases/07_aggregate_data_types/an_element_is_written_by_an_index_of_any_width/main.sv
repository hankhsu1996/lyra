// The value of an index expression picks the element a write changes, at
// whatever width and signedness the expression has, and an index out of bounds
// or with any bit x or z is invalid, so the write performs no operation (LRM
// 7.4.5). So an index whose low bits alone would name an element, and which as
// a whole names none, writes nothing. Bits of a vector are picked the same way
// (LRM 11.5.1).
module Top;
  typedef int up_t [8];
  typedef int down_t [7:0];
  typedef int around_t [-3:4];
  typedef int queue_t [$];

  up_t up;
  down_t down;
  around_t around;
  queue_t queue;
  bit [63:0] vector;
  bit [-2:5] ascending;

  function automatic void clear();
    up = '{default: 0};
    down = '{default: 0};
    around = '{default: 0};
    queue = '{1, 2, 3};
    vector = '0;
    ascending = '0;
  endfunction

  function automatic void write(
      input byte narrow, input longint signed_wide,
      input logic [3:0] four_state, input logic [99:0] widest, input bit one);
    up[narrow] = 1;
    up[signed_wide] += 2;
    up[four_state] = 3;
    up[widest] = 4;
    up[one]++;
    down[narrow] = 5;
    down[one] = 6;
    around[narrow - 4] = 7;
    around[signed_wide - 6] += 1;
    queue[one] = 9;
    queue[widest] = 10;
    vector[signed_wide +: 8] = 8'ha5;
    vector[widest + 40] = 1'b1;
    vector[four_state] ^= 1'b1;
    ascending[narrow - 2] = 1'b1;
    ascending[four_state] = 1'b1;
  endfunction

  initial begin
    clear();
    write(2, 3, 5, 6, 1);
    if (up != up_t'{0, 1, 1, 2, 0, 3, 4, 0}) $fatal(1, "up was %p", up);
    if (down != down_t'{0, 0, 0, 0, 0, 5, 6, 0})
      $fatal(1, "down was %p", down);
    if (around != around_t'{1, 7, 0, 0, 0, 0, 0, 0})
      $fatal(1, "around was %p", around);
    if (queue != queue_t'{1, 9, 3}) $fatal(1, "queue was %p", queue);
    if (vector !== 64'h0000_4000_0000_0508)
      $fatal(1, "vector was %h", vector);
    if (ascending !== 8'b0010_0001)
      $fatal(1, "ascending was %b", ascending);

    clear();
    write(-1, 64'sh1_0000_0001, 4'bx01x, 100'h1_0000_0000_0000_0002, 0);
    if (up != up_t'{1, 0, 0, 0, 0, 0, 0, 0}) $fatal(1, "up was %p", up);
    if (down != down_t'{0, 0, 0, 0, 0, 0, 0, 6})
      $fatal(1, "down was %p", down);
    if (around != around_t'{default: 0}) $fatal(1, "around was %p", around);
    if (queue != queue_t'{9, 2, 3}) $fatal(1, "queue was %p", queue);
    if (vector !== '0) $fatal(1, "vector was %h", vector);
    if (ascending !== '0) $fatal(1, "ascending was %b", ascending);

    $display("All checks passed");
    $finish;
  end
endmodule

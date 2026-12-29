// `Q[a:b]` where b is past the queue's last position is `Q[a:$]`, and where a
// is below zero is `Q[0:b]`, however far outside the bound lies: a number no
// queue is long enough to hold is still a known one, unlike a bound with an x
// or z bit, which makes the slice empty (LRM 7.10.1).
module Top;
  typedef int Ints[$];

  int source[$] = '{1, 2, 3, 4};
  int taken[$];

  logic [63:0] far = 64'h1_0000_0002;
  logic signed [127:0] farther = 128'sh1 << 100;
  logic signed [199:0] farthest = 200'sh1 << 180;
  logic signed [63:0] below = -64'sh1_0000_0002;
  logic signed [199:0] far_below = -(200'sh1 << 180);
  logic [63:0] unknown = 64'h1_0000_000x;

  initial begin
    taken = source[1:far];
    if (taken != Ints'{2, 3, 4}) $fatal(1, "1:far: %p", taken);
    taken = source[2:farther];
    if (taken != Ints'{3, 4}) $fatal(1, "2:farther: %p", taken);
    taken = source[3:farthest];
    if (taken != Ints'{4}) $fatal(1, "3:farthest: %p", taken);
    taken = source[below:1];
    if (taken != Ints'{1, 2}) $fatal(1, "below:1: %p", taken);
    taken = source[far_below:far];
    if (taken != Ints'{1, 2, 3, 4}) $fatal(1, "far_below:far: %p", taken);

    // So does a bound counted from one that lies outside.
    taken = source[below +: 64'h1_0000_0004];
    if (taken != Ints'{1, 2}) $fatal(1, "below +: %p", taken);
    taken = source[far -: 64'h1_0000_0001];
    if (taken != Ints'{3, 4}) $fatal(1, "far -: %p", taken);

    // A slice lying wholly outside the queue is empty.
    taken = source[far:far];
    if (taken.size() != 0) $fatal(1, "far:far: %p", taken);
    taken = source[far:farther];
    if (taken.size() != 0) $fatal(1, "far:farther: %p", taken);
    taken = source[far_below:below];
    if (taken.size() != 0) $fatal(1, "far_below:below: %p", taken);
    taken = source[0:unknown];
    if (taken.size() != 0) $fatal(1, "0:unknown: %p", taken);
    $display("All checks passed");
  end
endmodule

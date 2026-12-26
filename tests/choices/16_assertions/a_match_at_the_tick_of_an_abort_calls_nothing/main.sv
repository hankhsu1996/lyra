// Where an abort condition holds at the tick the evaluation it aborts would end
// at, the abort takes precedence (LRM 16.12.14). A subroutine attached to a
// sequence runs at every end point of it (LRM 16.11), and whether one that an
// aborted evaluation would have come to at that very tick is one of them is
// left open. Lyra has the abort end the evaluation before the tick is looked
// at, so none is, whatever the sequence is made of, whether or not it sets a
// variable, and however the abort stands around it.
module Top;
  localparam int P = 8;
  localparam int N = 40;

  logic clk = 0, a = 1, rst = 0, over = 0;
  int v = 0, now = 0;
  always #5 clk = ~clk;

  int calls[P], calls_at_abort[P], told_at_abort[P];

  function automatic void Hit(int p, int x);
    calls[p]++;
    if (rst) calls_at_abort[p]++;
  endfunction
  function automatic void Told(int p);
    if (rst) told_at_abort[p]++;
  endfunction

  default clocking @(posedge clk);
  endclocking

  property p_plain;
    sync_reject_on (rst) a ##1 (a, Hit(0, 0)) ##1 a;
  endproperty
  property p_window;
    int x = 0;
    sync_reject_on (rst) a ##[0:1] (a, x = v) ##[1:2] (a, Hit(1, x)) ##1 x >= 0;
  endproperty
  property p_repeated;
    int x = 0;
    sync_reject_on (rst) (a, x += v)[*1:3] ##1 (a, Hit(2, x)) ##1 !a;
  endproperty
  property p_accepts;
    int x = 0;
    sync_accept_on (rst) a ##[0:1] (a, x = v) ##[1:2] (a, Hit(3, x)) ##1 !a;
  endproperty
  // The outer one is in force where both conditions hold.
  property p_nested;
    int x = 0;
    sync_accept_on (rst) not sync_accept_on (rst)
      a ##[0:1] (a, x = v) ##[1:2] (a, Hit(4, x)) ##1 x >= 0;
  endproperty
  // The abort stands in what is asked for at a later tick.
  property p_later;
    int x = 0;
    a |=> sync_reject_on (rst)
      a ##[0:1] (a, x = v) ##[1:2] (a, Hit(5, x)) ##1 x >= 0;
  endproperty
  property p_always;
    int x = 0;
    a |-> always [0:1] sync_reject_on (rst)
      (a ##[0:1] (a, x = v) ##[1:2] (a, Hit(6, x)) ##1 x >= 0);
  endproperty
  property p_pair;
    int x = 0;
    sync_reject_on (rst)
      (a ##[0:1] (a, x = v) ##[1:2] (a, Hit(7, x))) intersect a ##[2:3] a;
  endproperty

  assert property (p_plain) else Told(0);
  assert property (p_window) else Told(1);
  assert property (p_repeated) else Told(2);
  assert property (p_accepts) Told(3); else;
  assert property (p_nested) Told(4); else;
  assert property (p_later) else Told(5);
  assert property (p_always) else Told(6);
  assert property (p_pair) else Told(7);

  initial begin
    for (now = 0; now < N; now++) begin
      rst = now % 10 == 9;
      v = now;
      #10;
    end
    $finish;
  end

  final begin
    for (int p = 0; p < P; p++) begin
      if (calls_at_abort[p] !== 0)
        $fatal(1, "property %0d: %0d calls at a tick of its abort", p,
               calls_at_abort[p]);
      if (calls[p] < N / 2) $fatal(1, "property %0d: %0d calls", p, calls[p]);
      // Each tick of the abort settles those in flight and the one beginning.
      if (told_at_abort[p] < 8)
        $fatal(1, "property %0d: %0d aborted", p, told_at_abort[p]);
    end
    $display("All checks passed");
  end
endmodule

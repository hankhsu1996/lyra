// A sampled value function called in a method of a class samples what the
// method names (LRM 16.9.3), and each specialization of a generic class has
// static properties of its own (LRM 8.25), so `$past` of one answers with what
// that specialization's own property held at the tick before, whatever another
// specialization's held. A class a module declares is a type of each instance
// (LRM 6.22), so a specialization on one is a specialization per instance.
package P;
  bit clk;

  class A;
  endclass

  class B;
  endclass

  class Track #(type T = A, int Init = 0);
    static int s = Init;

    static task prior(output int v);
      @(posedge clk);
      #1 v = $past(s, 1, , @(posedge clk));
    endtask
  endclass
endpackage

// Writes the property of the specialization on its own class before the first
// tick, and keeps what that specialization's reads answer.
module Leaf #(int Written = 0);
  import P::*;

  class Here;
  endclass

  typedef Track #(Here, 100) TrackHere;

  int prior[2] = '{-1, -1};

  initial #2 TrackHere::s = Written;

  initial begin
    TrackHere::prior(prior[0]);
    TrackHere::prior(prior[1]);
  end
endmodule

module Top;
  import P::*;

  typedef Track #(A, 3) TrackA;
  typedef Track #(B, 30) TrackB;

  Leaf #(200) one ();
  Leaf #(300) other ();

  int prior_a[2] = '{-1, -1};
  int prior_b[2] = '{-1, -1};

  always #5 clk = !clk;

  // The ticks at 5 and 15 sample each property as it was left before them, and
  // each read stands a step after its tick, so the most recent strictly prior
  // tick is that one. The first tick samples what the declaration assigned the
  // property of one and what a write gave the other's.
  initial begin
    #2 TrackB::s = 40;
    #10;
    TrackA::s = 5;
    TrackB::s = 50;
  end

  initial begin
    TrackA::prior(prior_a[0]);
    TrackA::prior(prior_a[1]);
  end

  initial begin
    TrackB::prior(prior_b[0]);
    TrackB::prior(prior_b[1]);
    #1 $finish;
  end

  final begin
    if (prior_a[0] !== 3 || prior_a[1] !== 5)
      $fatal(1, "one specialization read %p, expected '{3, 5}", prior_a);
    if (prior_b[0] !== 40 || prior_b[1] !== 50)
      $fatal(1, "the other read %p, expected '{40, 50}", prior_b);
    if (one.prior[0] !== 200 || one.prior[1] !== 200)
      $fatal(1, "one instance's read %p, expected '{200, 200}", one.prior);
    if (other.prior[0] !== 300 || other.prior[1] !== 300)
      $fatal(1, "the other's read %p, expected '{300, 300}", other.prior);
    $display("All checks passed");
  end
endmodule

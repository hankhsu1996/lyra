// A sampled value function may be called in procedural code (LRM 16.9.3),
// a function of a package and a method of a class the package declares among
// it. What it samples is a variable of the package or a static property of the
// class, whose sampled value at time 0 is the value its declaration assigns,
// and after time 0 the value it held in the Preponed region of the time slot
// (LRM 16.5.1).
package P;
  bit clk;
  int g = 7;

  function automatic int sampled_g();
    return $sampled(g);
  endfunction

  class Counter;
    static int s = 3;

    static function int sampled_s();
      return $sampled(s);
    endfunction

    static task prior_s(output int v);
      @(posedge clk);
      #1 v = $past(s, 1, , @(posedge clk));
    endtask
  endclass
endpackage

module Top;
  int at_zero_g, at_zero_s, same_slot_g, same_slot_s, later_g, later_s;
  int prior[2];

  always #5 P::clk = !P::clk;

  initial begin
    at_zero_g = P::sampled_g();
    at_zero_s = P::Counter::sampled_s();
    #2;
    P::g = 8;
    P::Counter::s = 4;
    // Written in this time slot, after its Preponed region.
    same_slot_g = P::sampled_g();
    same_slot_s = P::Counter::sampled_s();
    #1;
    later_g = P::sampled_g();
    later_s = P::Counter::sampled_s();
    #9 P::Counter::s = 5;
  end

  // The ticks at 5 and 15 sample s as 4 and 5, and each read stands a step
  // after its tick, so the most recent strictly prior tick is that one.
  initial begin
    P::Counter::prior_s(prior[0]);
    P::Counter::prior_s(prior[1]);
    #1 $finish;
  end

  final begin
    if (at_zero_g != 7 || at_zero_s != 3)
      $fatal(1, "at time 0 read %0d and %0d, expected 7 and 3", at_zero_g,
             at_zero_s);
    if (same_slot_g != 7 || same_slot_s != 3)
      $fatal(1, "in the writing slot read %0d and %0d, expected 7 and 3",
             same_slot_g, same_slot_s);
    if (later_g != 8 || later_s != 4)
      $fatal(1, "a slot later read %0d and %0d, expected 8 and 4", later_g,
             later_s);
    if (prior[0] != 4 || prior[1] != 5)
      $fatal(1, "the task read %p, expected '{4, 5}", prior);
    $display("All checks passed");
  end
endmodule

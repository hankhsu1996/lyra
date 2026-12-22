// A sampled value function may be called in procedural code (LRM 16.9.3), a
// method or a constructor of a class among it, where the clock it counts is the
// one it names. A class resolves its names in the scope declaring it, so what
// it samples is a variable of that scope -- the module, or a generate block of
// it -- or a static property of the class, and a value at the most recent
// strictly prior tick is the sampled value there (LRM 16.5.1).
module Top;
  typedef int ints_t[$];
  bit clk;
  int g = 0;
  int seen[$];
  int sampled_at_new;
  int inner_prior;

  always #5 clk = !clk;
  always @(posedge clk) g <= g + 1;

  class Reader;
    static int s = 7;

    // Constructed at time 0, where a sampled value is the default one: what
    // the declaration assigns.
    function new();
      sampled_at_new = $sampled(g);
    endfunction

    task run();
      repeat (3) begin
        @(posedge clk);
        #1 seen.push_back($past(g, 1, , @(posedge clk)));
        seen.push_back($past(s, 1, , @(posedge clk)));
        seen.push_back($sampled(s));
        seen.push_back(int'($rose(g[0], @(posedge clk))));
      end
    endtask
  endclass

  always @(posedge clk) Reader::s = Reader::s + 10;

  generate
    if (1) begin : b
      int h = 100;
      always @(posedge clk) h <= h + 1;

      class Inner;
        task prior(output int v);
          v = $past(h, 1, , @(posedge clk));
        endtask
      endclass

      // The tick at 35 samples h before that tick's update, as 103.
      initial begin
        static Inner i = new;
        #36 i.prior(inner_prior);
      end
    end
  endgenerate

  initial begin
    Reader r;
    r = new;
    r.run();
    #20 $finish;
  end

  // The ticks at 5, 15 and 25 sample g as 0, 1 and 2 and s as 7, 17 and 27,
  // and each read stands a step after its tick, so the most recent strictly
  // prior tick is that one; s and g then hold what that tick's updates wrote,
  // so g's least significant bit has risen against it at 6 and 26 and not at
  // 16.
  final begin
    if (sampled_at_new != 0)
      $fatal(1, "the constructor read %0d, expected 0", sampled_at_new);
    if (seen != ints_t'{0, 7, 17, 1, 1, 17, 27, 0, 2, 27, 37, 1})
      $fatal(1, "the method read %p", seen);
    if (inner_prior != 103)
      $fatal(1, "the generate block's class read %0d, expected 103",
             inner_prior);
    $display("All checks passed");
  end
endmodule

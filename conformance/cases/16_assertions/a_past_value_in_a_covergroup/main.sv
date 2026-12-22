// A sampled value function may stand in a coverage point's expression (LRM
// 16.9.3, 19.5), whether a module or a package declares the covergroup. What it
// reads is a variable of that declaring scope, and a value at the most recent
// strictly prior tick is the sampled value there (LRM 16.5.1).
package P;
  bit clk;
  int g = 0;

  covergroup cg;
    coverpoint $past(g, 1, , @(posedge clk)) { bins b[] = {[0:3]}; }
  endgroup
endpackage

module Top;
  int h = 0;

  always #5 P::clk = !P::clk;
  always @(posedge P::clk) begin
    P::g <= P::g + 1;
    h <= h + 1;
  end

  covergroup local_cg;
    coverpoint $past(h, 1, , @(posedge P::clk)) { bins b[] = {[0:3]}; }
  endgroup

  // The ticks at 5, 15 and 25 sample g and h as 0, 1 and 2, and each sample
  // is taken a step after its tick, so three of the four values are covered.
  initial begin
    static P::cg in_package = new;
    static local_cg in_module = new;
    repeat (3) begin
      @(posedge P::clk);
      #1;
      in_package.sample();
      in_module.sample();
    end
    if (in_package.get_inst_coverage() != 75.0)
      $fatal(1, "the package's covergroup covered %0.1f%%, expected 75%%",
             in_package.get_inst_coverage());
    if (in_module.get_inst_coverage() != 75.0)
      $fatal(1, "the module's covergroup covered %0.1f%%, expected 75%%",
             in_module.get_inst_coverage());
    $display("All checks passed");
    $finish;
  end
endmodule

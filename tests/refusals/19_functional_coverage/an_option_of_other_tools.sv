// options: --compat all
module Top;
  bit [3:0] v;
  covergroup cg;
    coverpoint v;
  endgroup
  cg g = new;

  initial g.option.weight = 2;
  initial $display(g.option.cross_auto_bin_max);  // refused: the 'cross_auto_bin_max' option is not yet supported
  initial $display("%p", g.option);  // refused: the 'cross_auto_bin_max' option is not yet supported
endmodule

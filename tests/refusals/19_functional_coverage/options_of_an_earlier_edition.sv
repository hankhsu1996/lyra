// options: --std 1800-2017
module Top;
  bit [3:0] v;
  covergroup cg;
    option.weight = 3;
    coverpoint v;
  endgroup
  cg g = new;

  initial $display(g.option.weight);
  initial $display("%p", g.option);  // refused: the type of 'option' is not yet supported under the edition of the standard asked for
  initial $display("%p", cg::type_option);  // refused: the type of 'type_option' is not yet supported under the edition of the standard asked for
endmodule

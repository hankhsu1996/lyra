module Top;
  bit [3:0] v, once, always_set;
  covergroup cg;
    coverpoint v;
  endgroup
  cg g = new;

  initial if (cg::type_option.weight == 3) once = 1;
  always_comb if (cg::type_option.weight == 3) always_set = 2;  // refused: watching a covergroup's options for a change is not yet supported
endmodule

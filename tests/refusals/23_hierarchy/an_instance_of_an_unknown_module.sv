// options: --ignore-unknown-modules
module Top;
  logic a = 0;
  Vendor_cell cell_of_it (.a(a));  // refused: instance 'cell_of_it' cannot be simulated, since the design has no definition of 'Vendor_cell'
endmodule

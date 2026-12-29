module Child (
    inout wire [3:0] p
);
endmodule

module Top;
  wire [3:0] same;
  wire [7:0] wider;
  Child of_its_width (.p(same));
  Child of_another (.p(wider));  // refused: an inout port connected to a net of a different width is not yet supported
endmodule

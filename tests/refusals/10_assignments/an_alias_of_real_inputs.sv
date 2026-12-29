module Middle (
    input real q,
    input real z
);
  alias q = z;  // refused: a connection or an alias reaching a net whose data type no net type resolves is not yet supported
endmodule

module Top;
  wire [3:0] a, b;
  alias a = b;
  Middle middle (.q(1.5), .z());
endmodule

primitive Inverter (o, i);
  output o;
  input i;
  table
    0 : 1;
    1 : 0;
  endtable
endprimitive

module Top;
  wire inverted, buffered, n, c, a, b, d, e;
  reg i, g, h;

  not built_in (buffered, i);
  Inverter defined (inverted, i);  // refused: a user-defined primitive instance is not yet supported
  nmos one_way (n, i, g);  // refused: a 'nmos' switch instance is not yet supported
  cmos pair (c, i, g, h);  // refused: a 'cmos' switch instance is not yet supported
  tran both_ways (a, b);  // refused: a 'tran' switch instance is not yet supported
  tranif1 gated (d, e, g);  // refused: a 'tranif1' switch instance is not yet supported
endmodule

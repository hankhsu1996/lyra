module Top;
  class Taken;
    function new(input int a);
    endfunction
  endclass

  class Given;  // refused: a constructor with an 'output' or 'inout' argument is not yet supported
    function new(output int a);
      a = 3;
    endfunction
  endclass

  int v;
  Taken taken = new(v);
  Given given;
  initial given = new(v);  // refused: a constructor with an 'output' or 'inout' argument is not yet supported
endmodule

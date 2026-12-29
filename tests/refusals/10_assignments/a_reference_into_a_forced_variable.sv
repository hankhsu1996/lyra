// options: --compat all
module Top;
  int rows[2][2];

  task automatic writes(ref int element);
    element = 5;
  endtask

  task automatic lends(ref int row[2]);
    writes(row[1]);
    #2 writes(row[1]);  // refused: lending part of a variable a procedural continuous assignment holds is not yet supported
  endtask

  initial lends(rows[1]);
  initial #1 force rows = '{'{1, 2}, '{1, 2}};
endmodule

module Top;
  logic [3:0] vector;
  int elements[3];

  task of_an_element(output int a = elements[1]);
    a = 1;
  endtask
  task of_a_bit(output logic a = vector[1]);  // refused: a default of an 'output' or 'inout' formal naming part of a packed value is not yet supported
    a = 1;
  endtask

  initial of_an_element();
  initial of_a_bit();
endmodule

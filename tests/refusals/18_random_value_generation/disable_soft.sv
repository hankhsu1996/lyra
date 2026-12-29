module Top;
  class Arrays;
    rand int flat[2];
    rand int rows[2][2];
    constraint c_flat {
      soft flat[0] == 1;
      disable soft flat[0];
    }
    constraint c_row {
      disable soft rows[0];  // refused: 'disable soft' naming an element that is neither integral nor a dynamic array or queue of integral or real values is not yet supported
    }
  endclass

  Arrays arrays = new;
  initial void'(arrays.randomize());
endmodule

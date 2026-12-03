// @measure: run
// @work: pass
//
// One pass flattens a five-by-five array of lanes into a vector, the shape of
// a permutation's state, with the lane width a local parameter worked out from
// the width each instance is handed. Both instances are handed one width, so
// the innermost loop runs to a count every object of the module agrees on; a
// build that reads it from the object cannot unroll that loop, and one that
// reads it as its value can. The state is mixed from the result after every
// pass, so no pass folds to a constant.
module Box #(
    parameter int Width = 100
);
  localparam int W = Width / 25;
  typedef logic [4:0][4:0][W-1:0] box_t;

  function automatic logic [Width-1:0] Flat(box_t state);
    automatic logic [Width-1:0] bits = '0;
    for (int y = 0; y < 5; y++)
      for (int x = 0; x < 5; x++)
        for (int z = 0; z < W; z++) bits[(5 * y + x) * W + z] = state[y][x][z];
    return bits;
  endfunction

  initial begin
    int num_passes;
    box_t state;
    logic [Width-1:0] acc;

    if (!$value$plusargs("work=%d", num_passes)) num_passes = 10;

    state = box_t'({(Width / 4) {4'b1011}});
    acc = '0;
    for (int pass = 0; pass < num_passes; pass++) begin
      acc   = acc ^ Flat(state);
      state = box_t'({acc[Width-2:0], acc[Width-1]} ^ Width'(pass));
    end

    $display("%m done: acc=%h", acc);
  end
endmodule

module Top;
  Box #(.Width(100)) a ();
  Box #(.Width(100)) b ();

  initial #1 $finish;
endmodule

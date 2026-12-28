// What a disable statement within a function does to a block that called the
// function is undefined (LRM 9.6.2), and a block of a recursive function calls
// the function it is in. Lyra ends the block for the call whose statement it
// is, as a labeled `break` does in other languages, and the calls around that
// one go on. So a call comes to one value, whether it is evaluated as the
// design is elaborated (LRM 13.4.3), as it is built, or while it runs. This
// case holds Lyra to that.
module Top;
  int tails = 0;

  // Every call is inside the block, and the last disables it.
  function automatic int down(int depth);
    begin : body
      if (depth == 0) disable body;
      void'(down(depth - 1));
      tails++;
      return 1;
    end
    return 100 + depth;
  endfunction

  // A call part way down disables it once the calls below it have returned.
  function automatic int middle(int depth);
    begin : span
      if (depth > 0) void'(middle(depth - 1));
      if (depth == 2) disable span;
      return 1;
    end
    return 100 + depth;
  endfunction

  // The innermost call disables the outer of two blocks from inside the inner,
  // and the calls around it stand inside both.
  function automatic int nested(int depth);
    int past = 0;
    begin : around
      begin : within_it
        if (depth == 0) disable around;
        past = nested(depth - 1);
      end
      past += 10;
    end
    return past + 1;
  endfunction

  localparam int kOuter = middle(4);
  localparam int kOwn = middle(2);
  localparam int kNested = nested(2);

  logic [middle(4):0] two_bits;

  int blocks = 0;
  for (genvar i = 0; i < middle(4) + 1; i++) begin : gen
    int built_with = middle(4);
    initial blocks++;
  end

  int depth = 4;
  int from_last = -1;
  int from_middle = -1;
  int from_own = -1;
  int from_nested = -1;
  initial begin
    from_last = down(3);
    from_middle = middle(depth);
    from_own = middle(depth - 2);
    from_nested = nested(depth - 2);
  end

  final begin
    if (from_last !== 1)
      $fatal(1, "from_last was %0d, expected 1", from_last);
    if (tails !== 3) $fatal(1, "tails was %0d, expected 3", tails);
    if (from_middle !== 1)
      $fatal(1, "from_middle was %0d, expected 1", from_middle);
    if (from_own !== 102)
      $fatal(1, "from_own was %0d, expected 102", from_own);
    if (from_nested !== 23)
      $fatal(1, "from_nested was %0d, expected 23", from_nested);
    if (kOuter !== 1) $fatal(1, "kOuter was %0d, expected 1", kOuter);
    if (kOwn !== 102) $fatal(1, "kOwn was %0d, expected 102", kOwn);
    if (kNested !== 23) $fatal(1, "kNested was %0d, expected 23", kNested);
    if ($bits(two_bits) !== 2)
      $fatal(1, "two_bits had %0d bits, expected 2", $bits(two_bits));
    if (blocks !== 2) $fatal(1, "blocks was %0d, expected 2", blocks);
    if (gen[1].built_with !== 1)
      $fatal(1, "gen[1].built_with was %0d, expected 1", gen[1].built_with);
    $display("All checks passed");
  end
endmodule

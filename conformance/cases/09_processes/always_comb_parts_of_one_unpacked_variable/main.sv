// The implicit sensitivity list of an always_comb holds the longest static
// prefix of each select the block reads, excepting any expression the block
// also writes (LRM 9.2.2.2.1), and an element select with a constant index or
// a member select extends a static prefix (LRM 11.5.3). One element of an
// unpacked array or structure can be assigned by one always_comb and another
// element by another, as long as their longest static prefixes do not overlap
// (LRM 9.2.2.2). So a procedure that gives its own part a default and then
// overrides it is sensitive to nothing of that part, a procedure reading one
// part is not run again by a write to a sibling part, and that holds whether
// the part is an element, a member, an element of an inner dimension, bits of
// one element, a member of an element, an element a generate loop's index
// names, or a part read inside a function the block calls. The same holds of
// an element of a packed array, at one dimension or two, that a generate
// loop's index or a module's parameter names, directly, through a constant
// function, through a constant the outer of two loops settles, or inside a
// function the loop's block declares, and of a window an event control in
// such a loop waits on. A select outside
// what it selects from, or with an x in its index, is invalid (LRM 7.4.5) and
// names nothing, so a write beside it runs no reader of it -- whether every
// object names the same index or each its own, and however wide the index --
// and a part-select partly outside names only the bits inside (LRM 11.5.1).
// An entry of an associative array each object names by its own key is read
// as that entry (LRM 7.8). An enumeration's
// value is integral (LRM 6.19), so a bit of it extends a static prefix as a bit
// of any vector does: a procedure giving one bit a value still reads another. A
// slice is one assignment to the elements it names (LRM 7.6), so an element it
// leaves as it was is no update of that element. Each procedure below counts
// its runs, and the count moves only when something on its own list changed.
// An unpacked union is one storage (LRM 7.3), so a write to a member runs a
// reader of the whole, unless it leaves the member as it was; how its members
// lie in that storage the standard does not require, so what a reader of
// another member sees is left alone.
module Top;
  typedef struct {
    logic [3:0] x;
    logic [3:0] y;
  } pair_t;

  logic [3:0] in0, in1;

  logic [3:0] elem [5:4];
  logic [3:0] elem_out0 = 4'hf, elem_out1 = 4'hf;
  int elem_runs0, elem_runs1;
  always_comb begin
    elem[4] = '0;
    elem[4] |= in0;
    elem_out0 = elem[4];
    elem_runs0 = elem_runs0 + 1;
  end
  always_comb begin
    elem[5] = '0;
    elem[5] |= in1;
    elem_out1 = elem[5];
    elem_runs1 = elem_runs1 + 1;
  end

  pair_t pair;
  logic [3:0] pair_out0 = 4'hf, pair_out1 = 4'hf;
  int pair_runs0, pair_runs1;
  always_comb begin
    pair.x = '0;
    pair.x |= in0;
    pair_out0 = pair.x;
    pair_runs0 = pair_runs0 + 1;
  end
  always_comb begin
    pair.y = '0;
    pair.y |= in1;
    pair_out1 = pair.y;
    pair_runs1 = pair_runs1 + 1;
  end

  logic [3:0] grid [2][2];
  logic [3:0] grid_out0 = 4'hf, grid_out1 = 4'hf;
  int grid_runs0, grid_runs1;
  always_comb begin
    grid[1][0] = '0;
    grid[1][0] |= in0;
    grid_out0 = grid[1][0];
    grid_runs0 = grid_runs0 + 1;
  end
  always_comb begin
    grid[1][1] = '0;
    grid[1][1] |= in1;
    grid_out1 = grid[1][1];
    grid_runs1 = grid_runs1 + 1;
  end

  // One element of an array of many dimensions, beside one another procedure
  // writes.
  logic [3:0] nested [2][2][2][2][2][2][2][2];
  logic [3:0] nested_out = 4'hf;
  int nested_runs;
  always_comb nested[1][1][1][1][1][1][1][0] = in1;
  always_comb begin
    nested_out = nested[1][1][1][1][1][1][1][1];
    nested_runs = nested_runs + 1;
  end

  // A slice of the innermost dimension, beside an element another procedure
  // writes, at two depths.
  logic [3:0] six_deep [2][2][2][2][2][4];
  logic [3:0] seven_deep [2][2][2][2][2][2][4];
  logic [3:0] six_deep_out [2];
  logic [3:0] seven_deep_out [2];
  int six_deep_runs, seven_deep_runs;
  always_comb six_deep[1][1][1][1][1][2] = in1;
  always_comb seven_deep[1][1][1][1][1][1][2] = in1;
  always_comb begin
    six_deep_out = six_deep[1][1][1][1][1][0:1];
    six_deep_runs = six_deep_runs + 1;
  end
  always_comb begin
    seven_deep_out = seven_deep[1][1][1][1][1][1][0:1];
    seven_deep_runs = seven_deep_runs + 1;
  end

  logic [3:0] word [2];
  logic word_out0 = 1'b0, word_out1 = 1'b1;
  int word_runs0, word_runs1;
  always_comb begin
    word[1][0] = '0;
    word[1][0] |= in0[0];
    word_out0 = word[1][0];
    word_runs0 = word_runs0 + 1;
  end
  always_comb begin
    word[1][3] = '0;
    word[1][3] |= in1[0];
    word_out1 = word[1][3];
    word_runs1 = word_runs1 + 1;
  end

  typedef enum logic [1:0] {
    kNone,
    kLow,
    kHigh,
    kBoth
  } flags_t;
  flags_t flags = kNone;
  logic flags_out = 1'b0;
  always_comb begin
    flags[0] = 1'b0;
    flags_out = flags[1];
  end

  pair_t pairs [2];
  logic [3:0] pairs_out0 = 4'hf, pairs_out1 = 4'hf;
  int pairs_runs0, pairs_runs1;
  always_comb begin
    pairs[0].y = '0;
    pairs[0].y |= in0;
    pairs_out0 = pairs[0].y;
    pairs_runs0 = pairs_runs0 + 1;
  end
  always_comb begin
    pairs[1].y = '0;
    pairs[1].y |= in1;
    pairs_out1 = pairs[1].y;
    pairs_runs1 = pairs_runs1 + 1;
  end

  // Stages held in one array, each reading the stage before it and giving its
  // own a default first. A stage is on the list of the one after it and of no
  // other.
  logic [3:0] stage [3];
  int stage_runs1, stage_runs2;
  always_comb begin
    stage[0] = '0;
    stage[0] |= in0;
  end
  always_comb begin
    stage[1] = '0;
    stage[1] |= stage[0];
    stage_runs1 = stage_runs1 + 1;
  end
  always_comb begin
    stage[2] = '0;
    stage[2] |= stage[1] ^ in1;
    stage_runs2 = stage_runs2 + 1;
  end

  // The same procedure written once for every element.
  logic [3:0] lane [4];
  logic [3:0] lane_out [4];
  for (genvar i = 0; i < 4; i++) begin : each_lane
    always_comb begin
      lane[i] = '0;
      for (int bit_index = 0; bit_index < 4; bit_index++) begin
        lane[i] |= (in0 + 4'(i)) & (4'h1 << bit_index);
      end
      lane_out[i] = lane[i];
    end
  end

  // A chain of stages written once, each reading the element its loop's index
  // names and writing the next, so each is on the list of the stage after it.
  logic [3:0] chain [4];
  always_comb chain[0] = in1;
  for (genvar i = 0; i < 3; i++) begin : each_stage
    always_comb chain[i + 1] = chain[i] + 4'h1;
  end

  // A part read inside a function the block calls.
  logic [3:0] held [7:5];
  logic [3:0] held_out = 4'hf;
  int held_runs;
  function automatic logic [3:0] middle();
    return held[6];
  endfunction
  always_comb begin
    held_out = middle();
    held_runs = held_runs + 1;
  end

  // A write that reaches a part by another way than naming it runs the
  // procedures reading what it reached: through an argument passed by
  // reference (LRM 13.5.2), as a slice, which is one assignment to all of it
  // (LRM 7.6), and as the whole variable. And a procedure reading the whole of
  // a variable is run by a write to any part of it.
  logic [3:0] lent [2];
  logic [3:0] lent_out0 = 4'hf, lent_out1 = 4'hf;
  int lent_runs0, lent_runs1;
  always_comb begin
    lent_out0 = lent[0];
    lent_runs0 = lent_runs0 + 1;
  end
  always_comb begin
    lent_out1 = lent[1];
    lent_runs1 = lent_runs1 + 1;
  end
  task automatic bump(ref logic [3:0] element);
    element = element + 4'h1;
  endtask

  logic [3:0] run [4];
  logic [3:0] run_out1 = 4'hf, run_out2 = 4'hf;
  always_comb run_out1 = run[1];
  always_comb run_out2 = run[2];

  logic [3:0] all [2];
  logic [3:0] all_out0 = 4'hf, all_out1 = 4'hf;
  always_comb all_out0 = all[0];
  always_comb all_out1 = all[1];

  logic [3:0] taken [2];
  logic [3:0] taken_copy [2];
  always_comb taken_copy = taken;

  int lent0_before, lent1_before;

  // An event control on one element is an event when that element's value
  // changes (LRM 9.4.2), and a change to a sibling is none.
  logic [3:0] event_on [2];
  int event_hits;
  always @(event_on[1]) event_hits = event_hits + 1;

  // A part written by a nonblocking assignment and one driven by a continuous
  // assignment reach their readers as a blocking write does.
  logic [3:0] later [2];
  logic [3:0] later_out1 = 4'hf;
  int later_runs0;
  logic [3:0] later_out0 = 4'hf;
  always_comb later_out1 = later[1];
  always_comb begin
    later_out0 = later[0];
    later_runs0 = later_runs0 + 1;
  end

  logic [3:0] driven [2];
  logic [3:0] driven_out = 4'hf;
  assign driven[1] = in1;
  always_comb driven_out = driven[1];

  // Assigning a variable the value it holds changes nothing, so no reader of
  // any part of it runs.
  logic [3:0] kept [2];
  int kept_runs;
  logic [3:0] kept_out = 4'hf;
  always_comb begin
    kept_out = kept[1];
    kept_runs = kept_runs + 1;
  end

  // An element select with a constant index extends a static prefix at every
  // dimension (LRM 11.5.3), so a write to an element seven dimensions down
  // runs its reader.
  logic [3:0] deep [2][2][2][2][2][2][2];
  logic [3:0] deep_out = 4'hf;
  always_comb deep_out = deep[1][0][1][0][1][0][1];

  // Two slices of one array are two parts of it (LRM 7.4.5). A procedure that
  // gives its own slice a default and reads it back is not on the list of one
  // doing the same with the other. A reader of a slice is run by a write to an
  // element in it and by no other, and a reader of an element is not run by a
  // slice written beside it.
  logic [3:0] halves [4];
  logic [3:0] low_copy [2], high_copy [2];
  always_comb begin
    halves[0:1] = '{4'h0, 4'h0};
    halves[0:1] = '{in0, in0};
    low_copy = halves[0:1];
  end
  always_comb begin
    halves[2:3] = '{4'h0, 4'h0};
    halves[2:3] = '{in1, in1};
    high_copy = halves[2:3];
  end

  logic [3:0] cut [4];
  logic [3:0] cut_low [2];
  logic [3:0] cut_out3 = 4'hf;
  int cut_low_runs, cut_runs3;
  always_comb begin
    cut_low = cut[0:1];
    cut_low_runs = cut_low_runs + 1;
  end
  always_comb begin
    cut_out3 = cut[3];
    cut_runs3 = cut_runs3 + 1;
  end
  int cut_low_before, cut_low_after_outside, cut_low_after_inside;
  int cut_low_after_other_slice;
  int cut3_before, cut3_after_other_slice;
  int cut_low_before_ends_kept, cut3_before_ends_kept;
  int cut_low_after_ends_kept, cut3_after_ends_kept;

  typedef union {
    logic [7:0]  narrow;
    logic [15:0] wide;
  } overlay_t;
  overlay_t overlay;
  overlay_t overlay_copy;
  int overlay_whole_runs;
  always_comb begin
    overlay_copy = overlay;
    overlay_whole_runs = overlay_whole_runs + 1;
  end
  int overlay_whole_before;
  int overlay_whole_after_member;
  int overlay_whole_after_same;

  // Parts each object of a generate loop names by its own index.
  logic [3:0][7:0] bus;
  int bus_runs [4];
  for (genvar i = 0; i < 4; i++) begin : each_bus
    logic [7:0] seen;
    always_comb begin
      seen = bus[i];
      bus_runs[i] = bus_runs[i] + 1;
    end
  end

  logic [1:0][1:0][3:0] tile;
  int tile_runs [4];
  for (genvar i = 0; i < 2; i++) begin : tile_row
    for (genvar j = 0; j < 2; j++) begin : tile_col
      logic [3:0] seen;
      always_comb begin
        seen = tile[i][j];
        tile_runs[i * 2 + j] = tile_runs[i * 2 + j] + 1;
      end
    end
  end

  function automatic int mirrored(int k);
    return 3 - k;
  endfunction
  logic [3:0][7:0] flip;
  int flip_runs [4];
  for (genvar i = 0; i < 4; i++) begin : each_flip
    logic [7:0] seen;
    always_comb begin
      seen = flip[mirrored(i)];
      flip_runs[i] = flip_runs[i] + 1;
    end
  end

  logic [3:0] source [4];
  int source_runs [4];
  for (genvar i = 0; i < 4; i++) begin : each_source
    logic [3:0] seen;
    function automatic logic [3:0] own();
      return source[i];
    endfunction
    always_comb begin
      seen = own();
      source_runs[i] = source_runs[i] + 1;
    end
  end

  Picker #(.P(1)) pick1 ();
  Picker #(.P(2)) pick2 ();

  // One body for objects whose index is wider than any integer: one names
  // element 2, one a position past every element whose low bits say 2, and one
  // holds an x.
  PickerBy #(.P(70'd2)) by_small ();
  PickerBy #(.P({4'b0100, 66'd2})) by_large ();
  PickerBy #(.P({68'd0, 2'b1x})) by_unknown ();

  // One body for objects naming an entry by their own key.
  PickerByKey #(.I(0), .K("a")) by_key_a ();
  PickerByKey #(.I(1), .K("b")) by_key_b ();

  // Three windows of four bits from 2, 5 and 8 of one byte: the second has
  // three bits inside it, the third none.
  logic [7:0] spans;
  int span_runs [3];
  for (genvar k = 0; k < 3; k++) begin : each_span
    logic [3:0] seen;
    always_comb begin
      seen = spans[k * 3 + 2 +: 4];
      span_runs[k] = span_runs[k] + 1;
    end
  end

  // A part an inner block names by a constant its outer block settles from
  // the outer index, and one more of its own.
  logic [3:0][7:0] rows;
  int row_runs [4];
  for (genvar i = 0; i < 2; i++) begin : each_row
    localparam int First = i * 2;
    for (genvar j = 0; j < 2; j++) begin : each_column
      logic [7:0] seen;
      always_comb begin
        seen = rows[First + j];
        row_runs[First + j] = row_runs[First + j] + 1;
      end
    end
  end

  // An event control each object waits with on the window its own index
  // names, which is an event only when a bit inside it changes (LRM 9.4.2).
  logic [7:0] watched;
  int watch_hits [2];
  for (genvar k = 0; k < 2; k++) begin : each_watch
    always @(watched[k * 4 +: 4]) watch_hits[k] = watch_hits[k] + 1;
  end

  // Selects that name nothing of what they select from.
  logic [3:0][7:0] wrapped;
  logic beyond;
  int beyond_runs;
  always_comb begin
    beyond = wrapped[1][8];
    beyond_runs = beyond_runs + 1;
  end

  localparam logic [1:0] kUnknown = 2'bx;
  logic [3:0][7:0] unknown_at;
  logic [7:0] unknown_seen;
  int unknown_runs;
  always_comb begin
    unknown_seen = unknown_at[kUnknown];
    unknown_runs = unknown_runs + 1;
  end

  logic [3:0][7:0] straddle;
  logic [3:0] straddle_seen;
  int straddle_runs;
  always_comb begin
    straddle_seen = straddle[1][6 +: 4];
    straddle_runs = straddle_runs + 1;
  end

  logic [3:0] straddle_low_seen;
  int straddle_low_runs;
  always_comb begin
    straddle_low_seen = straddle[1][-2 +: 4];
    straddle_low_runs = straddle_low_runs + 1;
  end

  int bus_before [4], bus_after [4];
  int tile_before [4], tile_after [4];
  int flip_before [4], flip_after [4];
  int source_before [4], source_after [4];
  int pick1_before, pick1_after, pick2_before, pick2_after;
  int by_small_before, by_large_before, by_unknown_before;
  int by_small_after, by_large_after, by_unknown_after;
  int span_before [3], span_after_high [3], span_after_low [3];
  int beyond_before, beyond_after;
  int unknown_before, unknown_after;
  int straddle_before, straddle_after_next, straddle_after_own;
  int straddle_low_before, straddle_low_after_next, straddle_low_after_own;
  int row_before [4], row_after [4];
  int watch_before [2], watch_after_high [2], watch_after_low [2];

  int event_after_sibling, event_after_own;
  int later0_before, later0_after;
  int kept_before, kept_after;

  int elem_before, pair_before, grid_before, word_before, pairs_before;
  int nested_before, nested_after_sibling;
  int six_deep_before, six_deep_after_sibling;
  int seven_deep_before, seven_deep_after_sibling;
  int stage1_before, stage2_before, held_before;
  int stage1_after_in1, stage2_after_in1;
  int held_after_sibling, held_after_own;

  initial begin
    in0 = 4'h5;
    in1 = 4'h3;
    held[5] = 4'h1;
    held[6] = 4'h2;
    held[7] = 4'h4;
    lent = '{4'h1, 4'h2};
    run = '{4'h0, 4'h0, 4'h0, 4'h0};
    all = '{4'h0, 4'h0};
    taken = '{4'h0, 4'h0};
    #1;
    lent0_before = lent_runs0;
    lent1_before = lent_runs1;
    bump(lent[1]);
    run[1:2] = '{4'h6, 4'h7};
    all = '{4'h8, 4'h9};
    taken[1] = 4'ha;
    elem_before = elem_runs0;
    pair_before = pair_runs0;
    grid_before = grid_runs0;
    nested_before = nested_runs;
    six_deep_before = six_deep_runs;
    seven_deep_before = seven_deep_runs;
    word_before = word_runs0;
    pairs_before = pairs_runs0;
    stage1_before = stage_runs1;
    stage2_before = stage_runs2;
    held_before = held_runs;
    // Only what the second procedure of each pair reads changes, and the bit
    // of `flags` its procedure reads.
    in1 = 4'hc;
    flags[1] = 1'b1;
    held[5] = 4'h8;
    held[7] = 4'h9;
    #1;
    stage1_after_in1 = stage_runs1;
    stage2_after_in1 = stage_runs2;
    held_after_sibling = held_runs;
    nested_after_sibling = nested_runs;
    six_deep_after_sibling = six_deep_runs;
    seven_deep_after_sibling = seven_deep_runs;
    nested[1][1][1][1][1][1][1][1] = 4'h6;
    six_deep[1][1][1][1][1][1] = 4'h8;
    seven_deep[1][1][1][1][1][1][1] = 4'h9;
    held[6] = 4'h7;
    #1;
    held_after_own = held_runs;
  end

  initial begin
    kept = '{4'h4, 4'h5};
    #10;
    event_on[0] = 4'h1;
    #1;
    event_after_sibling = event_hits;
    event_on[1] = 4'h2;
    #1;
    event_after_own = event_hits;
    later0_before = later_runs0;
    later[1] <= 4'h6;
    #1;
    later0_after = later_runs0;
    kept_before = kept_runs;
    kept = '{4'h4, 4'h5};
    #1;
    kept_after = kept_runs;
    deep[1][0][1][0][1][0][1] = 4'hb;
    #1;
    cut_low_before = cut_low_runs;
    cut[2] = 4'h1;
    #1;
    cut_low_after_outside = cut_low_runs;
    cut[1] = 4'h3;
    #1;
    cut_low_after_inside = cut_low_runs;
    cut[2:3] = '{4'h4, 4'h5};
    #1;
    cut_low_after_other_slice = cut_low_runs;
    cut3_before = cut_runs3;
    cut[0:1] = '{4'h6, 4'h7};
    #1;
    cut3_after_other_slice = cut_runs3;
    // Only the middle element of this slice changes: the one at each end is
    // written with what it holds.
    cut_low_before_ends_kept = cut_low_runs;
    cut3_before_ends_kept = cut_runs3;
    cut[1:3] = '{4'h7, 4'h8, 4'h5};
    #1;
    cut_low_after_ends_kept = cut_low_runs;
    cut3_after_ends_kept = cut_runs3;
  end

  initial begin
    overlay.wide = 16'h1234;
    #30;
    overlay_whole_before = overlay_whole_runs;
    overlay.narrow = 8'h56;
    #1;
    overlay_whole_after_member = overlay_whole_runs;
    overlay.narrow = 8'h56;
    #1;
    overlay_whole_after_same = overlay_whole_runs;
  end

  initial begin
    #50;
    bus_before = bus_runs;
    tile_before = tile_runs;
    flip_before = flip_runs;
    source_before = source_runs;
    pick1_before = pick1.runs;
    pick2_before = pick2.runs;
    by_small_before = by_small.runs;
    by_large_before = by_large.runs;
    by_unknown_before = by_unknown.runs;
    span_before = span_runs;
    beyond_before = beyond_runs;
    unknown_before = unknown_runs;
    straddle_before = straddle_runs;
    straddle_low_before = straddle_low_runs;
    row_before = row_runs;
    rows[3][0] = 1'b1;
    watched = 8'h00;
    #1;
    row_after = row_runs;
    watch_before = watch_hits;
    watched[6] = 1'b1;
    #1;
    watch_after_high = watch_hits;
    watched[1] = 1'b1;
    #1;
    watch_after_low = watch_hits;
    bus[2][5] = 1'b1;
    tile[1][0][2] = 1'b1;
    flip[1][0] = 1'b1;
    source[3] = 4'h1;
    pick1.store[2] = 8'h1;
    pick2.store[2] = 8'h1;
    by_small.store[2] = 8'h1;
    by_large.store[2] = 8'h1;
    for (int k = 0; k < 4; k++) by_unknown.store[k] = 8'h1;
    by_key_a.entries[0]["a"] = 3;
    by_key_b.entries[1]["b"] = 7;
    spans[7] = 1'b1;
    wrapped[2][0] = 1'b1;
    unknown_at[1] = 8'h5;
    straddle[2][0] = 1'b1;
    straddle[0][7] = 1'b1;
    #1;
    bus_after = bus_runs;
    tile_after = tile_runs;
    flip_after = flip_runs;
    source_after = source_runs;
    pick1_after = pick1.runs;
    pick2_after = pick2.runs;
    by_small_after = by_small.runs;
    by_large_after = by_large.runs;
    by_unknown_after = by_unknown.runs;
    span_after_high = span_runs;
    beyond_after = beyond_runs;
    unknown_after = unknown_runs;
    straddle_after_next = straddle_runs;
    straddle_low_after_next = straddle_low_runs;
    spans[2] = 1'b1;
    straddle[1][7] = 1'b1;
    straddle[1][0] = 1'b1;
    #1;
    span_after_low = span_runs;
    straddle_after_own = straddle_runs;
    straddle_low_after_own = straddle_low_runs;
  end

  final begin
    for (int i = 0; i < 4; i++) begin
      if (bus_after[i] !== bus_before[i] + (i == 2))
        $fatal(1, "a write to element 2 of a packed array ran object %0d %0d times",
               i, bus_after[i] - bus_before[i]);
      if (tile_after[i] !== tile_before[i] + (i == 2))
        $fatal(1, "a write to tile[1][0] ran object %0d %0d times", i,
               tile_after[i] - tile_before[i]);
      if (flip_after[i] !== flip_before[i] + (i == 2))
        $fatal(1, "a write to the element a constant function picks ran object %0d %0d times",
               i, flip_after[i] - flip_before[i]);
      if (source_after[i] !== source_before[i] + (i == 3))
        $fatal(1, "a write a function in a generate block reads ran object %0d %0d times",
               i, source_after[i] - source_before[i]);
    end
    for (int i = 0; i < 4; i++) begin
      if (row_after[i] !== row_before[i] + (i == 3))
        $fatal(1, "a write to rows[3] ran the reader of element %0d %0d times",
               i, row_after[i] - row_before[i]);
    end
    for (int k = 0; k < 2; k++) begin
      if (watch_after_high[k] !== watch_before[k] + (k == 1))
        $fatal(1, "a change of bit 6 was %0d events for the window from %0d",
               watch_after_high[k] - watch_before[k], k * 4);
      if (watch_after_low[k] !== watch_after_high[k] + (k == 0))
        $fatal(1, "a change of bit 1 was %0d events for the window from %0d",
               watch_after_low[k] - watch_after_high[k], k * 4);
    end
    if (pick1_after !== pick1_before || pick2_after !== pick2_before + 1)
      $fatal(1, "a write to element 2 ran the readers of elements 1 and 2 %0d and %0d times",
             pick1_after - pick1_before, pick2_after - pick2_before);
    if (by_small_after !== by_small_before + 1)
      $fatal(1, "a write to element 2 ran the reader of a wide index 2 %0d times",
             by_small_after - by_small_before);
    if (by_large_after !== by_large_before)
      $fatal(1, "a write to element 2 ran a reader past every element %0d times",
             by_large_after - by_large_before);
    if (by_unknown_after !== by_unknown_before)
      $fatal(1, "writes ran a reader at an index holding an x %0d times",
             by_unknown_after - by_unknown_before);
    if (by_key_a.seen !== 3 || by_key_b.seen !== 7)
      $fatal(1, "readers of entries named by key held %0d and %0d, expected 3 and 7",
             by_key_a.seen, by_key_b.seen);
    for (int k = 0; k < 3; k++) begin
      if (span_after_high[k] !== span_before[k] + (k == 1))
        $fatal(1, "a write to bit 7 ran the window from %0d %0d times", k * 3 + 2,
               span_after_high[k] - span_before[k]);
      if (span_after_low[k] !== span_after_high[k] + (k == 0))
        $fatal(1, "a write to bit 2 ran the window from %0d %0d times", k * 3 + 2,
               span_after_low[k] - span_after_high[k]);
    end
    if (beyond_after !== beyond_before)
      $fatal(1, "a write to the next element ran a reader of a bit outside its own %0d times",
             beyond_after - beyond_before);
    if (unknown_after !== unknown_before)
      $fatal(1, "a write ran a reader of an element at an unknown index %0d times",
             unknown_after - unknown_before);
    if (straddle_after_next !== straddle_before)
      $fatal(1, "a write to the next element ran a reader of a window partly outside %0d times",
             straddle_after_next - straddle_before);
    if (straddle_after_own !== straddle_after_next + 1)
      $fatal(1, "a write inside a window partly outside ran its reader %0d times",
             straddle_after_own - straddle_after_next);
    if (straddle_low_after_next !== straddle_low_before)
      $fatal(1, "a write to the element below ran a reader of a window partly below %0d times",
             straddle_low_after_next - straddle_low_before);
    if (straddle_low_after_own !== straddle_low_after_next + 1)
      $fatal(1, "a write inside a window partly below ran its reader %0d times",
             straddle_low_after_own - straddle_low_after_next);

    if (overlay_whole_after_member !== overlay_whole_before + 1)
      $fatal(1, "a write to a union member ran a reader of the union %0d times",
             overlay_whole_after_member - overlay_whole_before);
    if (overlay_copy.narrow !== 8'h56)
      $fatal(1, "a reader of the union held %h, expected 56",
             overlay_copy.narrow);
    if (overlay_whole_after_same !== overlay_whole_after_member)
      $fatal(1, "writing a union member the value it held ran its readers");
    if (event_after_sibling !== 0)
      $fatal(1, "a change to a sibling was %0d events for the element",
             event_after_sibling);
    if (event_after_own !== 1)
      $fatal(1, "a change to the element was %0d events, expected 1",
             event_after_own);
    if (later_out1 !== 4'h6)
      $fatal(1, "a nonblocking write left its reader at %h, expected 6",
             later_out1);
    if (later0_after !== later0_before)
      $fatal(1, "a nonblocking write ran a sibling's reader %0d times",
             later0_after - later0_before);
    if (driven_out !== 4'hc)
      $fatal(1, "a continuously driven element left its reader at %h",
             driven_out);
    if (kept_after !== kept_before)
      $fatal(1, "assigning the value held ran a reader %0d times",
             kept_after - kept_before);
    if (deep_out !== 4'hb)
      $fatal(1, "a part seven steps down left its reader at %h, expected b",
             deep_out);
    if (low_copy[1] !== 4'h5 || high_copy[1] !== 4'hc)
      $fatal(1, "slices held %h and %h, expected 5 and c", low_copy[1],
             high_copy[1]);
    if (cut_low_after_outside !== cut_low_before)
      $fatal(1, "a write to an element outside a slice ran its reader %0d times",
             cut_low_after_outside - cut_low_before);
    if (cut_low_after_inside !== cut_low_after_outside + 1)
      $fatal(1, "a write to an element in a slice ran its reader %0d times",
             cut_low_after_inside - cut_low_after_outside);
    if (cut_low_after_other_slice !== cut_low_after_inside)
      $fatal(1, "a write to another slice ran a slice's reader %0d times",
             cut_low_after_other_slice - cut_low_after_inside);
    if (cut_out3 !== 4'h5 || cut_low[0] !== 4'h6 || cut_low[1] !== 4'h7)
      $fatal(1, "after slice writes the readers held %h, %h and %h", cut_out3,
             cut_low[0], cut_low[1]);
    if (cut3_after_other_slice !== cut3_before)
      $fatal(1, "a slice written beside an element ran its reader %0d times",
             cut3_after_other_slice - cut3_before);
    if (cut_low_after_ends_kept !== cut_low_before_ends_kept ||
        cut3_after_ends_kept !== cut3_before_ends_kept)
      $fatal(1, "a slice keeping its end elements ran their readers %0d and %0d times",
             cut_low_after_ends_kept - cut_low_before_ends_kept,
             cut3_after_ends_kept - cut3_before_ends_kept);
    if (elem_out0 !== 4'h5 || elem_out1 !== 4'hc)
      $fatal(1, "elements were %h and %h, expected 5 and c", elem_out0,
             elem_out1);
    if (elem_runs0 !== elem_before)
      $fatal(1, "a write to a sibling element ran the procedure %0d more times",
             elem_runs0 - elem_before);
    if (pair_out0 !== 4'h5 || pair_out1 !== 4'hc)
      $fatal(1, "members were %h and %h, expected 5 and c", pair_out0,
             pair_out1);
    if (pair_runs0 !== pair_before)
      $fatal(1, "a write to a sibling member ran the procedure %0d more times",
             pair_runs0 - pair_before);
    if (grid_out0 !== 4'h5 || grid_out1 !== 4'hc)
      $fatal(1, "inner elements were %h and %h, expected 5 and c", grid_out0,
             grid_out1);
    if (nested_out !== 4'h6)
      $fatal(1, "the nested element was %h, expected 6", nested_out);
    if (nested_after_sibling !== nested_before)
      $fatal(1, "a write beside the nested element ran its reader %0d times",
             nested_after_sibling - nested_before);
    if (six_deep_out[1] !== 4'h8 || seven_deep_out[1] !== 4'h9)
      $fatal(1, "the innermost slices held %h and %h, expected 8 and 9",
             six_deep_out[1], seven_deep_out[1]);
    if (six_deep_after_sibling !== six_deep_before ||
        seven_deep_after_sibling !== seven_deep_before)
      $fatal(1, "a write beside a slice ran its reader %0d and %0d times",
             six_deep_after_sibling - six_deep_before,
             seven_deep_after_sibling - seven_deep_before);
    if (grid_runs0 !== grid_before)
      $fatal(1, "a write to a sibling inner element ran it %0d more times",
             grid_runs0 - grid_before);
    if (word_out0 !== 1'b1 || word_out1 !== 1'b0)
      $fatal(1, "bits of one element were %b and %b, expected 1 and 0",
             word_out0, word_out1);
    if (word_runs0 !== word_before)
      $fatal(1, "a write to another bit of the element ran it %0d more times",
             word_runs0 - word_before);
    if (flags_out !== 1'b1)
      $fatal(1, "a bit of an enumeration left its reader at %b, expected 1",
             flags_out);
    if (pairs_out0 !== 4'h5 || pairs_out1 !== 4'hc)
      $fatal(1, "members of two elements were %h and %h, expected 5 and c",
             pairs_out0, pairs_out1);
    if (pairs_runs0 !== pairs_before)
      $fatal(1, "a write to a sibling element's member ran it %0d more times",
             pairs_runs0 - pairs_before);

    if (stage[1] !== 4'h5 || stage[2] !== 4'h9)
      $fatal(1, "stages were %h and %h, expected 5 and 9", stage[1], stage[2]);
    if (stage1_after_in1 !== stage1_before)
      $fatal(1, "a write to the stage after it ran a stage %0d more times",
             stage1_after_in1 - stage1_before);
    if (stage2_after_in1 !== stage2_before + 1)
      $fatal(1, "one change the last stage reads ran it %0d times, expected 1",
             stage2_after_in1 - stage2_before);

    for (int i = 0; i < 4; i++) begin
      if (lane_out[i] !== 4'h5 + 4'(i))
        $fatal(1, "lane %0d was %h, expected %h", i, lane_out[i], 4'h5 + 4'(i));
    end
    if (chain[3] !== 4'hf)
      $fatal(1, "the last stage of a chain was %h, expected f", chain[3]);

    if (held_out !== 4'h7) $fatal(1, "held_out was %h, expected 7", held_out);
    if (held_after_sibling !== held_before)
      $fatal(1, "a write the function does not read ran it %0d more times",
             held_after_sibling - held_before);
    if (held_after_own !== held_after_sibling + 1)
      $fatal(1, "a write the function reads ran it %0d times, expected 1",
             held_after_own - held_after_sibling);
    if (lent_out1 !== 4'h3)
      $fatal(1, "a write through a reference left the reader at %h, expected 3",
             lent_out1);
    if (lent_runs1 !== lent1_before + 1)
      $fatal(1, "a write through a reference ran its reader %0d times",
             lent_runs1 - lent1_before);
    if (lent_runs0 !== lent0_before)
      $fatal(1, "a write through a reference ran a sibling's reader %0d times",
             lent_runs0 - lent0_before);
    if (run_out1 !== 4'h6 || run_out2 !== 4'h7)
      $fatal(1, "after a slice write the readers held %h and %h, expected 6, 7",
             run_out1, run_out2);
    if (all_out0 !== 4'h8 || all_out1 !== 4'h9)
      $fatal(1, "after a whole write the readers held %h and %h, expected 8, 9",
             all_out0, all_out1);
    if (taken_copy[1] !== 4'ha)
      $fatal(1, "a reader of the whole held %h after a part was written",
             taken_copy[1]);
    $display("All checks passed");
  end
endmodule

// One body for every object, each reading the element its own parameter
// names.
module Picker #(
    parameter int P = 0
);
  logic [3:0][7:0] store;
  logic [7:0] seen;
  int runs;
  always_comb begin
    seen = store[P];
    runs = runs + 1;
  end
endmodule

// The same, by an index wider than any integer.
module PickerBy #(
    parameter logic [69:0] P = 0
);
  logic [3:0][7:0] store;
  logic [7:0] seen;
  int runs;
  always_comb begin
    seen = store[P];
    runs = runs + 1;
  end
endmodule

// The same, reading an entry of an associative array its parameters name, by
// an element index and a key (LRM 7.8).
module PickerByKey #(
    parameter int I = 0,
    parameter string K = ""
);
  int entries [2][string] = '{'{"a": 0, "b": 0}, '{"a": 0, "b": 0}};
  int seen;
  always_comb seen = entries[I][K];
endmodule

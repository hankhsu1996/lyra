// A slice of an unpacked array is an unpacked array (LRM 7.4.6), and an array
// method's index locators and `item.index` answer an element's actual index
// (LRM 7.12.1, 7.12.4). The standard fixes how many elements a slice has and
// not which range indexes them, nor which of two ranges a conditional operator
// over arrays of equivalent types returns (LRM 6.22.2, 11.4.11). The front end
// types a slice with the bounds it selects -- from its base where it evaluates
// the base, and from the array's lower bound for `+:` or its upper bound for
// `-:` where it does not, as in the arm of a conditional whose condition it
// knows is false -- a conditional with its first operand's range, and an
// operator with its operands' range where they share one and from zero where
// they do not; its constant evaluation and its range queries (LRM 20.7) answer
// an index in that range. Lyra numbers the elements the same way when the
// program runs, whether a select names constant bounds, bounds the program
// computes, or bounds a generate loop's genvar places, and an index outside
// that range or with an unknown bit selects nothing (LRM 11.5.1). This case
// holds Lyra to that.
module Top;
  typedef logic [9:8] low_pair_t;
  localparam bit Never = 0;
  localparam logic Unknown = 1'bx;
  localparam logic [1:0] Partly = 2'b1x;
  localparam int At = 4;
  int six [0:5] = '{10, 20, 30, 40, 50, 60};
  int dynamic [] = '{10, 20, 30, 40, 50, 60};
  int two [0:1] = '{7, 8};
  int from_two [2:5] = '{20, 30, 40, 50};
  int from_zero [0:3] = '{0, 1, 2, 3};
  logic [15:8] v = 8'b1010_0110;
  logic [7:0] wide = 8'hA5;
  logic [3:0] narrow = 4'b0010;
  logic [15:12][0:0] nested = '0;
  low_pair_t low_pair = 2'b01;
  logic pick = 1;
  int low_bit = 10;
  logic [31:0] unknown_low_bit = {31'b0, 1'bx};
  logic [32:0] past_int_index = 33'h1_0000_0008;
  logic [7:-8] below_zero = 16'b0110_1001_0011_1100;
  int negative_index = -1;
  int found [$];
  int unique_found [$];
  int chosen_found [$];
  int untaken_found [$];
  int index_total;
  int computed_total;
  logic computed_bit;
  logic untaken_bit;
  int negated_shared_left;
  int pair_index_total [3];
  int pair_first [3];
  int pair_untaken [3];
  int pair_varying [3];
  int pair_dynamic_total [3];
  int pair_streamed [3];
  logic pair_bit [3];
  logic pair_unknown_bit [3];
  logic pair_past_int_bit [3];
  logic pair_negative_bit [3];
  logic pair_cast_bit [3];
  int unknown_total;
  int partly_total;
  int down_total;
  int untaken_down_total;
  int pair_dynamic_up_total [3];
  logic pair_descending_bit [3];
  int pair_left [3];
  int pair_high [3];
  int pair_matching_left [3];
  int pair_mixed_left [3];
  int pair_typical_total [3];
  int pair_sometimes_matching_left [3];
  int computed_down_total;
  int computed_down_found [$];
  logic computed_down_bit;

  for (genvar k = 0; k < 3; k++) begin : pairs
    int pair_found [$];
    int pair_chosen [$];
    initial begin
      #1;
      pair_index_total[k] = six[k*2 +: 2].sum() with (item.index);
      pair_bit[k] = $sampled(v[8+k*2 +: 2])[9+k*2];
      pair_unknown_bit[k] =
          $sampled(v[8+k*2 +: 2])[(8 + k*2) ^ unknown_low_bit];
      pair_past_int_bit[k] = $sampled(v[8+k*2 +: 2])[past_int_index + k*2];
      pair_negative_bit[k] =
          $sampled(below_zero[-2+k*2 +: 2])[negative_index + k*2];
      pair_found = six[k*2 +: 2].find_index with (item == six[k*2 + 1]);
      pair_first[k] = pair_found.size() == 1 ? pair_found[0] : -1;
      pair_chosen = (Never ? six[k*2 +: 2] : two).find_index with (item == 8);
      pair_untaken[k] = pair_chosen.size() == 1 ? pair_chosen[0] : -1;
      pair_chosen = (k != 1 ? six[k*2 +: 2] : two).find_index with (
          item == 8 || item == 10);
      pair_varying[k] = pair_chosen.size() == 1 ? pair_chosen[0] : -1;
      pair_dynamic_total[k] = dynamic[k*2 : k*2 + 1].sum() with (item.index);
      pair_streamed[k] =
          {>>{(k >= 0 ? six[k*2 +: 2] : two) with [k*2 + 1]}};
      pair_cast_bit[k] = $sampled(low_pair_t'(v[8+k*2 +: 2]))[9];
      pair_dynamic_up_total[k] = dynamic[k*2 +: 2].sum() with (item.index);
      pair_descending_bit[k] = $sampled(v[9+k*2 : 8+k*2])[9+k*2];
      pair_left[k] = $left(six[k*2 +: 2]);
      pair_high[k] = $high(v[8+k*2 +: 2]);
      pair_matching_left[k] = $left(v[8+k*2 +: 2] & v[8+k*2 +: 2]);
      pair_mixed_left[k] = $left(v[8+k*2 +: 2] & narrow[1:0]);
      pair_typical_total[k] = (two : six[k*2 +: 2] : two).sum() with (
          item.index);
      pair_sometimes_matching_left[k] = $left(v[8+k*2 +: 2] & low_pair);
    end
  end

  initial begin
    int at;
    at = 2;
    found = six[2:3].find_index with (item == 40);
    unique_found = six[2:3].unique_index;
    unique_found.sort();
    index_total = six[2:3].sum() with (item.index);
    computed_total = six[at +: 2].sum() with (item.index);
    computed_down_total = six[at -: 2].sum() with (item.index);
    computed_down_found = six[at -: 2].find_index with (item == 20);
    chosen_found = (pick ? from_two : from_zero).find_index with (item == 30);
    untaken_found = (Never ? six[At +: 2] : two).find_index with (item == 8);
    unknown_total =
        (Unknown &&& Never ? six[At +: 2] : two).sum() with (item.index);
    partly_total =
        (Partly &&& Never ? six[At +: 2] : two).sum() with (item.index);
    down_total = six[At -: 2].sum() with (item.index);
    untaken_down_total =
        (Never ? six[At -: 2] : two).sum() with (item.index);
    negated_shared_left = $left((-v[15:12]) + (-nested));
    #1;
    computed_bit = $sampled(v[low_bit +: 2])[9];
    computed_down_bit = $sampled(v[low_bit -: 2])[15];
    untaken_bit = $sampled(Never ? wide[At +: 4] : narrow)[1];
  end

  final begin
    if (found.size() !== 1 || found[0] !== 3)
      $fatal(1, "find_index on a slice [2:3] was %p, expected '{3}", found);
    if (unique_found.size() !== 2 || unique_found[0] !== 2 ||
        unique_found[1] !== 3)
      $fatal(1, "unique_index on a slice [2:3] was %p, expected '{2, 3}",
             unique_found);
    if (index_total !== 5)
      $fatal(1, "the indices of a slice [2:3] summed to %0d, expected 5",
             index_total);
    if (computed_total !== 1)
      $fatal(1, "a slice of a computed base summed to %0d, expected 1",
             computed_total);
    if (computed_bit !== v[11])
      $fatal(1, "a select into a part-select of a computed base read %b, expected %b",
             computed_bit, v[11]);
    if (computed_down_total !== 9)
      $fatal(1, "a -: slice of a computed base summed to %0d, expected 9",
             computed_down_total);
    if (computed_down_found.size() !== 1 || computed_down_found[0] !== 4)
      $fatal(1, "find_index on a -: slice of a computed base was %p, expected '{4}",
             computed_down_found);
    if (computed_down_bit !== v[10])
      $fatal(1, "a select into a -: part-select of a computed base read %b, expected %b",
             computed_down_bit, v[10]);
    if (pair_sometimes_matching_left[0] !== 9 ||
        pair_sometimes_matching_left[1] !== 1 ||
        pair_sometimes_matching_left[2] !== 1)
      $fatal(1, "$left of an operator whose parts match in one block was %p, expected '{9, 1, 1}",
             pair_sometimes_matching_left);
    if (pair_index_total[0] !== 1 || pair_index_total[1] !== 5 ||
        pair_index_total[2] !== 9)
      $fatal(1, "the generated slices' indices summed to %p, expected '{1, 5, 9}",
             pair_index_total);
    if (pair_first[0] !== 1 || pair_first[1] !== 3 || pair_first[2] !== 5)
      $fatal(1, "find_index on the generated slices was %p, expected '{1, 3, 5}",
             pair_first);
    if (pair_bit[0] !== v[9] || pair_bit[1] !== v[11] || pair_bit[2] !== v[13])
      $fatal(1, "a select into the generated part-selects read %p", pair_bit);
    if (pair_unknown_bit[0] !== 1'bx || pair_unknown_bit[1] !== 1'bx ||
        pair_unknown_bit[2] !== 1'bx)
      $fatal(1, "an unknown select into the generated part-selects read %p, expected x",
             pair_unknown_bit);
    if (pair_past_int_bit[0] !== 1'bx || pair_past_int_bit[1] !== 1'bx ||
        pair_past_int_bit[2] !== 1'bx)
      $fatal(1, "a select past what an int holds read %p, expected x",
             pair_past_int_bit);
    if (pair_negative_bit[0] !== below_zero[-1] ||
        pair_negative_bit[1] !== below_zero[1] ||
        pair_negative_bit[2] !== below_zero[3])
      $fatal(1, "a negative select into the generated part-selects read %p",
             pair_negative_bit);
    if (chosen_found.size() !== 1 || chosen_found[0] !== 3)
      $fatal(1, "find_index on a conditional of two ranges was %p, expected '{3}",
             chosen_found);
    if (untaken_found.size() !== 1 || untaken_found[0] !== 1)
      $fatal(1, "find_index past an untaken slice was %p, expected '{1}",
             untaken_found);
    if (pair_untaken[0] !== 1 || pair_untaken[1] !== 1 || pair_untaken[2] !== 1)
      $fatal(1, "the generated conditionals' find_index was %p, expected '{1, 1, 1}",
             pair_untaken);
    if (pair_varying[0] !== 0 || pair_varying[1] !== 1)
      $fatal(1, "a predicate set by each block found %p, expected 0, 1 first",
             pair_varying);
    if (unknown_total !== 9)
      $fatal(1, "a conditional with an unknown condition summed %0d, expected 9",
             unknown_total);
    if (partly_total !== 9)
      $fatal(1, "a conditional with a partly unknown condition summed %0d, expected 9",
             partly_total);
    if (down_total !== 7)
      $fatal(1, "the indices of a slice [3:4] summed to %0d, expected 7",
             down_total);
    if (untaken_down_total !== 9)
      $fatal(1, "the indices past an untaken -: slice summed to %0d, expected 9",
             untaken_down_total);
    if (pair_dynamic_up_total[0] !== 1 || pair_dynamic_up_total[1] !== 1 ||
        pair_dynamic_up_total[2] !== 1)
      $fatal(1, "the generated dynamic +: slices summed to %p, expected '{1, 1, 1}",
             pair_dynamic_up_total);
    if (pair_descending_bit[0] !== v[9] || pair_descending_bit[1] !== v[11] ||
        pair_descending_bit[2] !== v[13])
      $fatal(1, "a select into the generated descending slices read %p",
             pair_descending_bit);
    if (pair_dynamic_total[0] !== 1 || pair_dynamic_total[1] !== 5 ||
        pair_dynamic_total[2] !== 9)
      $fatal(1, "the generated dynamic slices summed to %p, expected '{1, 5, 9}",
             pair_dynamic_total);
    if (pair_streamed[0] !== 20 || pair_streamed[1] !== 40 ||
        pair_streamed[2] !== 60)
      $fatal(1, "the generated streams with a range read %p, expected '{20, 40, 60}",
             pair_streamed);
    if (pair_cast_bit[0] !== v[9] || pair_cast_bit[1] !== v[11] ||
        pair_cast_bit[2] !== v[13])
      $fatal(1, "a select into the generated casts read %p", pair_cast_bit);
    if (pair_left[0] !== 0 || pair_left[1] !== 2 || pair_left[2] !== 4)
      $fatal(1, "$left of the generated slices was %p, expected '{0, 2, 4}",
             pair_left);
    if (pair_high[0] !== 9 || pair_high[1] !== 11 || pair_high[2] !== 13)
      $fatal(1, "$high of the generated part-selects was %p, expected '{9, 11, 13}",
             pair_high);
    if (pair_matching_left[0] !== 9 || pair_matching_left[1] !== 11 ||
        pair_matching_left[2] !== 13)
      $fatal(1, "$left of an operator over matching parts was %p, expected '{9, 11, 13}",
             pair_matching_left);
    if (pair_mixed_left[0] !== 1 || pair_mixed_left[1] !== 1 ||
        pair_mixed_left[2] !== 1)
      $fatal(1, "$left of an operator over differing parts was %p, expected '{1, 1, 1}",
             pair_mixed_left);
    if (pair_typical_total[0] !== 1 || pair_typical_total[1] !== 5 ||
        pair_typical_total[2] !== 9)
      $fatal(1, "the generated min:typ:max slices summed to %p, expected '{1, 5, 9}",
             pair_typical_total);
    if (negated_shared_left !== 15)
      $fatal(1, "$left of an operator over negated parts sharing a range was %0d, expected 15",
             negated_shared_left);
    if (untaken_bit !== narrow[1])
      $fatal(1, "a select past an untaken part-select read %b, expected %b",
             untaken_bit, narrow[1]);
    $display("All checks passed");
  end
endmodule

// An event control on a part of a variable is an event where that part changes
// (LRM 9.4.2), wherever in the variable the part lies and whatever else waits
// beside it. So a change of one bit wakes each wait on a part holding it, once,
// and no wait on any other: for bits next to one another, for slices that end
// one bit apart, for one holding nearly the whole, and for slices no wait on a
// single bit stands beside. A wait for an edge of a bit (LRM 9.4.2, Table 9-2)
// or for an edge of a slice, which is one of its least significant bit, stands
// beside waits for any change of the same bits; so do waits on the whole
// variable and one of a process that stops at another event in between. An
// element far into a dynamic array is a part the same way, and a slice of one
// past every element it can have reads the default of each (LRM 7.4.5) however
// far past it lies, so giving the array elements leaves it so.
//
// Every wait stands before the first change, which a #0 delay sees to (LRM
// 4.4.2.3), and each change is let settle before the next. The same changes are
// made at time zero and again once time has advanced.
module Top;
  logic [255:0] v = '0;

  int bit_31 = 0, bit_32 = 0, bit_63 = 0, bit_64 = 0, bit_64_too = 0;
  always @(v[31]) bit_31++;
  always @(v[32]) bit_32++;
  always @(v[63]) bit_63++;
  always @(v[64]) bit_64++;
  always @(v[64]) bit_64_too++;

  int rises_63 = 0, falls_63 = 0, edges_64 = 0;
  always @(posedge v[63]) rises_63++;
  always @(negedge v[63]) falls_63++;
  always @(edge v[64]) edges_64++;

  int to_62 = 0, to_63 = 0, to_64 = 0, from_64 = 0, over_words = 0;
  int slice_rises = 0;
  always @(v[62:60]) to_62++;
  always @(v[63:60]) to_63++;
  always @(v[64:60]) to_64++;
  always @(v[67:64]) from_64++;
  always @(v[230:20]) over_words++;
  always @(posedge v[70:63]) slice_rises++;

  int whole = 0;
  always @(v) whole++;

  logic [255:0] slices_only = '0;
  int lower_half = 0, inside_it = 0, past_it = 0;
  always @(slices_only[127:0]) lower_half++;
  always @(slices_only[99:70]) inside_it++;
  always @(slices_only[200:71]) past_it++;

  // Stops at another event between two waits on the bit.
  event waits_again;
  int in_turn = 0;
  initial
    forever begin
      @(v[63]) in_turn++;
      @waits_again;
    end

  bit far[];
  int far_element = 0, near_element = 0;
  initial far = new[100001];
  always @(far[100000]) far_element++;
  always @(far[3]) near_element++;
  bit past_every_element[8];
  always_comb past_every_element = far[64'sh7fff_ffff_ffff_fff0+:8];

  task automatic settle(bit at_zero);
    if (at_zero) begin
      #0;
      #0;
    end else begin
      #1;
    end
  endtask

  task automatic flip(int at, bit at_zero);
    v[at] = ~v[at];
    settle(at_zero);
  endtask

  task automatic expect_count(string name, int counted, int expected, bit at_zero);
    if (counted !== expected)
      $fatal(1, "%s was %0d, expected %0d, %s time zero", name, counted, expected,
             at_zero ? "at" : "after");
  endtask

  task automatic change_and_check(bit at_zero);
    settle(at_zero);
    {bit_31, bit_32, bit_63, bit_64, bit_64_too} = '0;
    {rises_63, falls_63, edges_64, slice_rises} = '0;
    {to_62, to_63, to_64, from_64, over_words} = '0;
    {whole, in_turn, far_element, near_element} = '0;
    {lower_half, inside_it, past_it} = '0;

    flip(31, at_zero);
    flip(32, at_zero);
    flip(32, at_zero);
    flip(62, at_zero);
    flip(63, at_zero);
    flip(63, at_zero);
    flip(64, at_zero);
    flip(66, at_zero);
    flip(255, at_zero);
    // One change of a bit in each of two words, the second in a slice that
    // begins in the first word and does not hold the bit changed there.
    v = v ^ ((256'b1 << 64) | (256'b1 << 31));
    settle(at_zero);
    // One change of bits on both sides, in three words.
    v[130:62] = ~v[130:62];
    settle(at_zero);
    ->waits_again;
    settle(at_zero);
    v[130:62] = ~v[130:62];
    settle(at_zero);
    ->waits_again;
    settle(at_zero);
    v = v;
    settle(at_zero);
    far[100000] = ~far[100000];
    settle(at_zero);
    slices_only[80] = ~slices_only[80];
    settle(at_zero);
    slices_only[80] = ~slices_only[80];
    settle(at_zero);
    slices_only[150] = ~slices_only[150];
    settle(at_zero);
    far = new[far.size() + 1](far);
    settle(at_zero);

    expect_count("bit_31", bit_31, 2, at_zero);
    expect_count("bit_32", bit_32, 2, at_zero);
    expect_count("bit_63", bit_63, 4, at_zero);
    expect_count("bit_64", bit_64, 4, at_zero);
    expect_count("bit_64_too", bit_64_too, 4, at_zero);
    expect_count("rises_63", rises_63, 2, at_zero);
    expect_count("falls_63", falls_63, 2, at_zero);
    expect_count("edges_64", edges_64, 4, at_zero);
    expect_count("to_62", to_62, 3, at_zero);
    expect_count("to_63", to_63, 5, at_zero);
    expect_count("to_64", to_64, 7, at_zero);
    expect_count("from_64", from_64, 5, at_zero);
    expect_count("over_words", over_words, 11, at_zero);
    expect_count("slice_rises", slice_rises, 2, at_zero);
    expect_count("whole", whole, 12, at_zero);
    expect_count("in_turn", in_turn, 2, at_zero);
    expect_count("far_element", far_element, 1, at_zero);
    expect_count("near_element", near_element, 0, at_zero);
    expect_count("lower_half", lower_half, 2, at_zero);
    expect_count("inside_it", inside_it, 2, at_zero);
    expect_count("past_it", past_it, 3, at_zero);
    foreach (past_every_element[i])
      expect_count("past_every_element", int'(past_every_element[i]), 0, at_zero);
  endtask

  initial begin
    change_and_check(1'b1);
    // Back to where the changes began, with every wait standing.
    #1 v = '0;
    #1 change_and_check(1'b0);
    $display("All checks passed");
    $finish;
  end
endmodule

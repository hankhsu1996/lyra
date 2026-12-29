// A modport may give a name to a range of the elements of an array (LRM 25.5.4),
// and a slice of the name may reach past the range. The standard does not say
// what a slice partly outside what it selects from does (LRM 7.4.5). Lyra takes
// each position outside as an invalid index of its own, so a write leaves it
// alone, even where the array has an element there that the range does not. This
// case holds Lyra to that at both ends of the range, for a slice wider than it,
// and for one wholly outside or at an unknown index, written at once and by a
// nonblocking assignment, and for a range that itself reaches past the array.
interface Bus;
  logic [7:0] words[6];
  modport view(output .middle(words[1:4]), output .tail(words[4:7]));
endinterface

module Writes(Bus.view bus);
  task automatic past(logic [31:0] at);
    bus.middle[at +: 2] = '{8'ha0, 8'ha1};
  endtask
  task automatic later(int at);
    bus.middle[at +: 3] <= '{8'hb0, 8'hb1, 8'hb2};
  endtask
  task automatic wide(int at);
    bus.middle[at +: 6] = '{8'hc0, 8'hc1, 8'hc2, 8'hc3, 8'hc4, 8'hc5};
  endtask
  task automatic at_the_tail();
    bus.tail[5:6] = '{8'hd0, 8'hd1};
    bus.tail[7] = 8'hd2;
  endtask
endmodule

module Top;
  Bus bus();
  Writes writes(bus);

  task automatic clear();
    foreach (bus.words[i]) bus.words[i] = 8'(i);
  endtask

  task automatic expect_words(string what, logic [7:0] expected[6]);
    if (bus.words !== expected)
      $fatal(1, "%s left %p, expected %p", what, bus.words, expected);
  endtask

  initial begin
    clear();
    writes.past(0);
    expect_words("a write before", '{8'h0, 8'ha1, 8'h2, 8'h3, 8'h4, 8'h5});
    clear();
    writes.past(4);
    expect_words("a write past", '{8'h0, 8'h1, 8'h2, 8'h3, 8'ha0, 8'h5});
    clear();
    writes.past(5);
    writes.past(-1);
    writes.past(32'h7fff_ffff);
    writes.past(32'h8000_0000);
    writes.past('x);
    writes.wide(-100);
    writes.wide(32'h8000_0000);
    expect_words("a write outside", '{8'h0, 8'h1, 8'h2, 8'h3, 8'h4, 8'h5});
    writes.at_the_tail();
    expect_words("a tail write", '{8'h0, 8'h1, 8'h2, 8'h3, 8'h4, 8'hd0});
    clear();
    writes.wide(0);
    expect_words("a wide write", '{8'h0, 8'hc1, 8'hc2, 8'hc3, 8'hc4, 8'h5});
    clear();
    writes.later(-1);
    writes.later(3);
    #1;
    expect_words("the later writes", '{8'h0, 8'hb2, 8'h2, 8'hb0, 8'hb1, 8'h5});
    $display("All checks passed");
  end
endmodule

// An index of an associative array is evaluated in terms of a cast to the index
// type (LRM 7.8.4), in a constraint as anywhere, so a random index of a 4-state
// type reaches the entry its value names once cast: a negative one, and one
// whose bits past the index type the cast drops. A random variable is chosen
// 2-state values only (LRM 18.3).
module Top;
  class Item;
    rand logic [31:0] same_width;
    rand logic [63:0] wider;
    int negative[int];
    int positive[int];
    constraint reaches {
      negative[same_width] == 7;
      positive[wider] == 3;
    }
  endclass

  initial begin
    automatic Item item = new;
    item.negative[-1] = 7;
    item.negative[4] = 1;
    item.positive[5] = 3;
    item.positive[6] = 1;
    repeat (4) begin
      if (item.randomize() !== 1) $fatal(1, "randomize found no solution");
      if (item.same_width !== 32'hffff_ffff)
        $fatal(1, "a negative entry was missed: %h", item.same_width);
      if (int'(item.wider) !== 5)
        $fatal(1, "a wider index missed its entry: %h", item.wider);
    end
    if (item.negative.num() !== 2 || item.positive.num() !== 2)
      $fatal(1, "a constraint made an entry");
    $display("All checks passed");
  end
endmodule

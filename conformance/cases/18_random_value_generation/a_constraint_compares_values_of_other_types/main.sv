// A constraint's operands are integral or real, and a subexpression may have
// operands of another type where its result is integral or real and it reads
// no random variable (LRM 18.3): two strings compared, two unpacked
// structures, two unpacked arrays of integers, two of reals. Each comparison
// has the value it has anywhere else, and the random variable it is equated
// with takes that value.
typedef struct {
  int a;
  int b;
} pair_t;
typedef int row_t[2];
typedef real level_t[2];

class Holder;
  rand bit by_name;
  rand bit by_pair;
  rand bit by_row;
  rand bit by_levels;
  string name = "abc";
  pair_t p = '{3, 4};
  row_t row = '{1, 2};
  level_t levels = '{1.0, 2.0};

  constraint other_types {
    by_name == (name == "abc");
    by_pair == (p == pair_t'{3, 5});
    by_row == (row == row_t'{1, 2});
    by_levels == (levels == level_t'{1.0, 2.0});
  }
endclass

module Top;
  initial begin
    Holder held;
    int answered;
    held = new;
    held.by_name = 0;
    held.by_pair = 1;
    held.by_row = 0;
    held.by_levels = 0;
    answered = held.randomize();
    if (answered !== 1) $fatal(1, "randomize answered %0d", answered);
    if (held.by_name !== 1 || held.by_pair !== 0 || held.by_row !== 1 ||
        held.by_levels !== 1)
      $fatal(1, "comparisons of other types read %0d %0d %0d %0d",
             held.by_name, held.by_pair, held.by_row, held.by_levels);
    $display("All checks passed");
  end
endmodule

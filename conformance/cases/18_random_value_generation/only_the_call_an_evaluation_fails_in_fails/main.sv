// @reports: error count=4
//
// Where a constraint cannot be evaluated an error is generated and
// `randomize()` fails, leaving every random variable at the value it held (LRM
// 18.5.12, 18.6.3). That is of the one call: the calls before and after it, in
// which the same constraint can be evaluated, succeed.
module Top;
  class Leaf;
    bit [7:0] state;
  endclass

  class Holder;
    rand bit [7:0] x;
    Leaf leaf;
    constraint c { x == leaf.state; }
  endclass

  initial begin
    automatic Holder h = new;
    automatic Leaf leaf = new;
    $display("Ready for the report");
    for (int n = 0; n < 12; n++) begin
      automatic bit [7:0] held = h.x;
      int answered;
      leaf.state = 8'(100 + n / 2);
      h.leaf = (n % 3 == 1) ? null : leaf;
      answered = h.randomize();
      if (answered !== int'(n % 3 != 1))
        $fatal(1, "call %0d answered %0d", n, answered);
      if (h.x !== ((n % 3 == 1) ? held : leaf.state))
        $fatal(1, "call %0d left x at %0d", n, h.x);
    end
    $display("All checks passed");
  end
endmodule

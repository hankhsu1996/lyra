// @remakes: $root Leaf
//
// A module two levels below the top declares one more variable, which nothing
// outside it reads. What it publishes differs, so it is another class and its
// body is made. The modules holding it state only that they hold an instance of
// it; which class that instance is belongs to how the design is built, so they
// stay as they were, and the design root states the new class.

module Leaf;
  int a = 1;
  int b = 2;
  initial #1 $display("%0d", a);
endmodule

module Mid;
  Leaf leaf ();
  initial #2 $display("mid");
endmodule

module Top;
  Mid mid ();
endmodule

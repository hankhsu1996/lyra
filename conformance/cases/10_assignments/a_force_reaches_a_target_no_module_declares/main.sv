// A `force` decides what its target holds until its `release` (LRM 10.6.2)
// wherever the target is declared: a static property of a class (LRM 8.9), one
// of a class each specialization has its own of (LRM 8.25), a variable of a
// package (LRM 26.3) and a static variable of a named block (LRM 6.21). What a
// procedure of a module works out from the target, and from the very input the
// target's own procedure reads, follows the value it then shows.
package Shared;
  logic kept;
endpackage

class Plain;
  static logic held;
endclass

class Sized #(int width = 1);
  static logic [width-1:0] held;
endclass

module Top;
  logic for_class = 0, for_sized = 0, for_package = 0, for_block = 0;
  logic by_class, by_sized, by_package, by_block;

  always_comb Plain::held = for_class;
  always_comb by_class = Plain::held ^ for_class;

  always_comb Sized#(3)::held = {3{for_sized}};
  always_comb by_sized = ^Sized#(3)::held ^ for_sized;

  always_comb Shared::kept = for_package;
  always_comb by_package = Shared::kept ^ for_package;

  initial begin : named
    static logic held;
  end
  always_comb named.held = for_block;
  always_comb by_block = named.held ^ for_block;

  task automatic drive(logic value);
    for_class = value;
    for_sized = value;
    for_package = value;
    for_block = value;
  endtask

  task automatic check(string at, logic [3:0] expected);
    if ({by_class, by_sized, by_package, by_block} !== expected)
      $fatal(1, "%s: class=%b sized=%b package=%b block=%b", at,
             by_class, by_sized, by_package, by_block);
  endtask

  initial begin
    #1 check("low", 4'b0000);
    drive(1);
    #1 check("high", 4'b0000);
    force named.held = 0;
    #1 check("block forced", 4'b0001);
    force Shared::kept = 0;
    #1 check("package forced", 4'b0011);
    force Sized#(3)::held = 3'b000;
    #1 check("specialization forced", 4'b0111);
    force Plain::held = 0;
    #1 check("class forced", 4'b1111);
    drive(0);
    #1 check("low under the forces", 4'b0000);
    drive(1);
    release Plain::held;
    release Sized#(3)::held;
    release Shared::kept;
    release named.held;
    #1 drive(0);
    #1 drive(1);
    #1 check("released", 4'b0000);
    $display("All checks passed");
  end
endmodule

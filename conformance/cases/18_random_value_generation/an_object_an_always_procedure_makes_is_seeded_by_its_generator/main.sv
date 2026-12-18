// An object is seeded with the next value of the generator of the thread that
// creates it (LRM 18.14.1), and an always procedure's thread is seeded from its
// instance's initialization RNG, which every instance of a module starts from
// the same default seed. So two instances whose always procedures make an
// object at the same point of their draws make objects that draw alike, and
// one whose procedure drew first makes an object seeded further along, which
// draws otherwise.
class Box;
  rand int unsigned v;
endclass

module Maker #(
    parameter bit DrawFirst = 0
);
  logic go = 0;
  int unsigned made;
  always @(go) begin
    Box box;
    if (DrawFirst) void'($urandom);
    box = new;
    if (!box.randomize()) $fatal(1, "randomize failed");
    made = box.v;
  end
endmodule

module Top;
  Maker #(.DrawFirst(0)) first ();
  Maker #(.DrawFirst(0)) second ();
  Maker #(.DrawFirst(1)) drew ();

  initial begin
    #1;
    first.go = 1;
    second.go = 1;
    drew.go = 1;
    #1;
    if (first.made !== second.made)
      $fatal(1, "objects made at the same point drew %0h and %0h", first.made,
             second.made);
    if (drew.made === first.made)
      $fatal(1, "an object made after a draw drew %0h, as one made before it",
             drew.made);
    $display("All checks passed");
  end
endmodule

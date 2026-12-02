// An implicit list built from a read through a handle. An always_comb lists
// the longest static prefix of each read (LRM 9.2.2.2.1), which ends at the
// handle, since what it holds is no value known once the design is elaborated
// (LRM 11.5.3), but the same clause says references to class objects "do not
// add anything", which leaves open whether a class handle read through is
// listed at all. An `@*` adds "all nets and variables that are read by the
// statement" (LRM 9.4.2.2), which leaves open whether the variable a handle
// reaches is one of them, as it is of an event control on the same expression
// (LRM 9.4.2, 25.9). Lyra's choice: every implicit list holds each read as its
// longest static prefix, so a read through a class handle or a virtual
// interface lists the variable holding the handle, and the list, built once,
// follows no handle. Assigning the handle runs the block again, and writing
// what it reaches does not.
class Item;
  int x;
endclass

interface Bus;
  logic [7:0] data = 8'h00;
endinterface

module Top;
  Bus first ();
  Bus second ();
  virtual Bus star_bus = first;

  Item held = new;
  Item other = new;
  int comb_x;
  int star_x;
  logic [7:0] star_data;

  always_comb comb_x = held.x;
  always @* star_x = held.x;
  always @* star_data = star_bus.data;

  initial begin
    #1 begin
      other.x = 5;
      second.data = 8'h0F;
    end
    #1 begin
      held = other;
      star_bus = second;
    end
    #1 begin
      other.x = 7;
      second.data = 8'h33;
    end
    #1;
    if (comb_x !== 5)
      $fatal(1, "an always_comb through a class handle holds %0d, expected 5", comb_x);
    if (star_x !== 5)
      $fatal(1, "an @* through a class handle holds %0d, expected 5", star_x);
    if (star_data !== 8'h0F)
      $fatal(1, "an @* through a virtual interface holds %h, expected 0f", star_data);
    $display("All checks passed");
  end
endmodule

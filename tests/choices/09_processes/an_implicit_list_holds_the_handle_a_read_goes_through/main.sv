// An implicit list built from a read through a virtual interface. An
// always_comb lists the longest static prefix of each read (LRM 9.2.2.2.1),
// which ends at the handle, since what it holds is no value known once the
// design is elaborated (LRM 11.5.3). An `@*` adds "all nets and variables that
// are read by the statement" (LRM 9.4.2.2), as an event control on the same
// expression follows a component of the interface (LRM 9.4.2, 25.9), while LRM
// 25.9 also says such components "cannot be used in ... sensitivity lists".
// Lyra's choice: both lists hold the variable holding the handle, and the
// list, built once, follows no handle. Assigning the handle runs the block
// again, and writing what it reaches does not.
interface Bus;
  logic [7:0] data = 8'h00;
endinterface

module Top;
  Bus first ();
  Bus second ();
  virtual Bus bus = first;

  logic [7:0] comb_data;
  logic [7:0] star_data;

  always_comb comb_data = bus.data;
  always @* star_data = bus.data;

  initial begin
    #1 second.data = 8'h0F;
    #1 bus = second;
    #1 second.data = 8'h33;
    #1;
    if (comb_data !== 8'h0F)
      $fatal(1, "an always_comb through a virtual interface holds %h, expected 0f", comb_data);
    if (star_data !== 8'h0F)
      $fatal(1, "an @* through a virtual interface holds %h, expected 0f", star_data);
    $display("All checks passed");
  end
endmodule

// Each member of an alias list is a `net_lvalue` (LRM 10.11, Syntax 10-6), and
// the select that ends one may name a member of a structure (LRM A.8.4). So a
// member of a net is aliased as a part-select of a vector net is: the two names
// are one physical net, a driver of either is seen through both, and the
// members no alias names go on resolving alone.
module Top;
  typedef struct packed {
    logic [3:0] high;
    logic [3:0] low;
  } halves_t;
  typedef struct {
    logic [3:0] code;
    logic [7:0] data;
  } parts_t;

  wire halves_t packed_net;
  wire parts_t  parts_net;
  wire [3:0] first;
  wire [7:0] second;

  alias packed_net.low = first;
  alias parts_net.data = second;

  logic [3:0] from_vector = 4'h5;
  logic [7:0] from_member = 8'ha6;
  assign first = from_vector;
  assign parts_net.data = from_member;
  assign packed_net.high = 4'h9;

  initial begin
    #1;
    if (packed_net !== 8'h95) $fatal(1, "packed_net was %h", packed_net);
    if (second !== 8'ha6) $fatal(1, "second was %h", second);
    if (parts_net.code !== 4'bz) $fatal(1, "code was %b", parts_net.code);
    from_vector = 4'hc;
    from_member = 8'h3b;
    #1;
    if (packed_net.low !== 4'hc) $fatal(1, "low was %h", packed_net.low);
    if (second !== 8'h3b) $fatal(1, "second became %h", second);
    $display("All checks passed");
  end
endmodule

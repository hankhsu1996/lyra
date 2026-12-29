module Top;
  typedef struct {
    logic a;
    logic b;
  } pair_t;
  pair_t value;
  wire pair_t one_delay;
  wire pair_t two_delays;
  wire [1:0] vector;

  assign #1 one_delay = value;
  assign #(1, 2) vector = {value.a, value.b};
  assign #(1, 2) two_delays = value;  // refused: rise, fall and turn-off delays on a target holding no integral value are not yet supported, since the standard chooses among them only for a scalar or a vector net
endmodule

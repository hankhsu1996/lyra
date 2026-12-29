module Top;
  typedef struct packed {
    logic a;
    logic b;
  } packed_pair_t;
  typedef struct {
    logic a;
    logic b;
  } pair_t;
  bit clk;
  pair_t held;
  packed_pair_t packed_held;
  clocking cb @(posedge clk);
    output held, packed_held;
  endclocking
  initial cb.held <= '{1, 0};
  initial cb.held.a <= 1;  // refused: a drive of a member of a clocking output is not yet supported
  initial cb.packed_held.a <= 1;  // refused: a drive of a member of a clocking output is not yet supported
endmodule

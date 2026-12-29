module Top;
  real r;
  enum logic [1:0] {
    A,
    B
  } state;
  logic [3:0] vector;

  initial void'(std::randomize(vector[0], state));
  initial void'(std::randomize(r));  // refused: randomizing a listed 'real' variable is not yet supported
  initial void'(std::randomize(state[0]));  // refused: randomizing a listed part of a variable other than its bits, or bits of an enumerated type, is not yet supported
endmodule

// Assertions run for N ticks, an attempt beginning at each. What is in flight
// is bounded whatever N is: an attempt ends within a few ticks, or goes on
// alike with others and the same values as they (LRM 16.10, 16.14.6.1). So a
// step adds no code, and the program holds nothing more for it. The attempts
// are ones a tick begins and ones a procedure's run does, one of them and more
// than one between two ticks, with values of their own and with an operand
// evaluated for each attempt apart.
// @each-adds: held.most bytes while not ranking at most 1 along llvm
module Top #(parameter int N = 4);
  logic clk = 0;
  logic never = 0;
  int n = 0;

  property Ends;
    int v;
    (1, v = n) |-> ##[1:3] v <= n;
  endproperty
  a_ends: assert property (@(posedge clk) Ends);

  property Stays;
    int v;
    (1, v = n % 2) |-> ##[1:$] never && v == 0;
  endproperty
  a_stays: assert property (@(posedge clk) Stays);

  always @(posedge clk) begin
    automatic int v = n;
    n <= n + 1;
    p_ends: assert property (@(posedge clk) 1 |-> ##[1:3] v >= 0);
    p_stays: assert property (@(posedge clk) 1 |-> ##[1:$] never && v % 2 == 0);
    p_parts: assert property (@(posedge clk)
      (1 ##[1:3] v >= 0) and (1 ##[1:2] v >= 0));
    for (int i = 0; i < 7; i++) begin
      p_many: assert property (@(posedge clk) 1 |-> ##[1:3] v + i >= 0);
    end
  end

  initial begin
    repeat (2 * N) #5 clk = ~clk;
    $finish;
  end
endmodule

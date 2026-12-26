// A local variable of a property may be of any type an assertion may use (LRM
// 16.6, 16.10), and carries a value of it from where a match sets it to where a
// later condition reads it: two states or four, wide, a string, a real, or an
// unpacked structure. Two ways of matching that set different values go on
// apart, also where the values differ only in an unknown bit.
//
// One stream of small numbers is spelled in each type, so the same attempts
// hold and the same fail whichever type carries the value.
module Carries #(
    type T = int
) (
    input logic clk, a, b,
    input T v, w
);
  property p_one;
    T x;
    (a, x = v) |=> ##[0:3] (w === x);
  endproperty
  property p_either;
    T x;
    ((a, x = v) or (b, x = w)) ##1 1 |-> ##[1:3] (w === x);
  endproperty

  int one_held[$], one_failed[$], either_held[$], either_failed[$];

  assert property (@(posedge clk) p_one) one_held.push_back($time);
  else one_failed.push_back($time);
  assert property (@(posedge clk) p_either) either_held.push_back($time);
  else either_failed.push_back($time);

  function automatic void Check(
      string name, int one_holds[$], int one_fails[$], int either_holds[$],
      int either_fails[$]);
    if (one_held != one_holds || one_failed != one_fails)
      $fatal(1, "one %s: held %p, failed %p, expected %p and %p", name,
             one_held, one_failed, one_holds, one_fails);
    if (either_held != either_holds || either_failed != either_fails)
      $fatal(1, "either %s: held %p, failed %p, expected %p and %p", name,
             either_held, either_failed, either_holds, either_fails);
  endfunction
endmodule

module Top;
  localparam int N = 200;

  typedef struct {
    string name;
    logic [7:0] parts[2];
  } record_t;

  logic clk = 0;
  logic a = 0, b = 0;
  int v = 0, w = 0;
  logic [1:0] v_logic, w_logic;
  logic [199:0] v_wide, w_wide;
  string v_string, w_string;
  real v_real, w_real;
  record_t v_record, w_record;

  always #5 clk = ~clk;

  Carries #(int) as_int (.clk, .a, .b, .v, .w);
  Carries #(logic [1:0]) as_logic (.clk, .a, .b, .v(v_logic), .w(w_logic));
  Carries #(logic [199:0]) as_wide (.clk, .a, .b, .v(v_wide), .w(w_wide));
  Carries #(string) as_string (.clk, .a, .b, .v(v_string), .w(w_string));
  Carries #(real) as_real (.clk, .a, .b, .v(v_real), .w(w_real));
  Carries #(record_t) as_record (.clk, .a, .b, .v(v_record), .w(w_record));

  // The values 0 to 3, two of which have an unknown bit.
  function automatic logic [1:0] Logic(int value);
    case (value)
      0: return 2'b00;
      1: return 2'b0x;
      2: return 2'b0z;
      default: return 2'b01;
    endcase
  endfunction
  function automatic string String(int value);
    return $sformatf("a string longer than a few words, numbered %0d", value);
  endfunction
  // Two records differ in one part alone.
  function automatic record_t Record(int value);
    return '{
        name: value < 2 ? "low" : "high",
        parts: '{8'h5A, value % 2 == 0 ? 8'h00 : 8'h0x}};
  endfunction

  logic at_a[N], at_b[N];
  int at_v[N], at_w[N];

  logic [31:0] r = 32'h1B873593;
  function automatic int Next(int below);
    r ^= r << 13;
    r ^= r >> 17;
    r ^= r << 5;
    return int'(r[30:0]) % below;
  endfunction

  initial begin
    // An attempt whose antecedent does not match is counted nowhere.
    $assertvacuousoff(0);
    for (int k = 0; k < N; k++) begin
      a = k < N - 6 && Next(2) != 0;
      b = k < N - 6 && Next(2) != 0;
      v = Next(4);
      w = Next(4);
      v_logic = Logic(v);
      w_logic = Logic(w);
      v_wide = {{99{1'b1}}, Logic(v), {99{1'b1}}};
      w_wide = {{99{1'b1}}, Logic(w), {99{1'b1}}};
      v_string = String(v);
      w_string = String(w);
      v_real = v + 0.5;
      w_real = w + 0.5;
      v_record = Record(v);
      w_record = Record(w);
      at_a[k] = a;
      at_b[k] = b;
      at_v[k] = v;
      at_w[k] = w;
      #10;
    end
    $finish;
  end

  // The last of the `most` ticks from `t` looked at for the value `x`, and
  // whether it came.
  function automatic bit Comes(int t, int most, int x, output int at);
    for (at = t; at < t + most - 1; at++) if (at_w[at] == x) return 1;
    return at_w[at] == x;
  endfunction

  final begin
    automatic int one_holds[$], one_fails[$], either_holds[$], either_fails[$];
    for (int s = 0; s < N - 6; s++) begin
      automatic int at, at_other;
      automatic bit holds, other_holds;
      if (at_a[s]) begin
        holds = Comes(s + 1, 4, at_v[s], at);
        if (holds) one_holds.push_back(10 * at + 5);
        else one_fails.push_back(10 * at + 5);
      end
      if (!at_a[s] && !at_b[s]) continue;
      holds = 1;
      other_holds = 1;
      at = 0;
      at_other = 0;
      if (at_a[s]) holds = Comes(s + 2, 3, at_v[s], at);
      if (at_b[s]) other_holds = Comes(s + 2, 3, at_w[s], at_other);
      if (at_other > at) at = at_other;
      if (holds && other_holds) either_holds.push_back(10 * at + 5);
      else either_fails.push_back(10 * at + 5);
    end
    one_holds.sort();
    either_holds.sort();
    if (one_holds.size() < 20 || one_fails.size() < 20
        || either_holds.size() < 20 || either_fails.size() < 20)
      $fatal(1, "the stream reaches too few of either answer");
    as_int.Check("int", one_holds, one_fails, either_holds, either_fails);
    as_logic.Check("logic", one_holds, one_fails, either_holds, either_fails);
    as_wide.Check("wide", one_holds, one_fails, either_holds, either_fails);
    as_string.Check(
        "string", one_holds, one_fails, either_holds, either_fails);
    as_real.Check("real", one_holds, one_fails, either_holds, either_fails);
    as_record.Check(
        "record", one_holds, one_fails, either_holds, either_fails);
    $display("All checks passed");
  end
endmodule

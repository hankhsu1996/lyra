// Two type references compare equal if, and only if, the types they refer to
// match, under each of ==, !=, === and !==, and a case statement whose
// expression is a type reference takes the item whose type matches (LRM 6.23,
// 6.22.1). A typedef of a type matches it, `byte` matches `bit signed [7:0]`,
// and a type of another state count, sign or range matches neither. The
// comparison is a constant expression, so a parameter and a generate condition
// take it as a procedure and an initializer do.
module Judge #(
    parameter type T = int
);
  localparam bit kIsInt = type(T) == type(int);
  int branch = 0;

  if (type(T) == type(int)) begin : when_int
    int marked = 1;
  end else begin : when_other
    int marked = 2;
  end

  int marked = -1;
  initial begin
    if (kIsInt) marked = 1;
    else marked = 2;
    case (type(T))
      type(int): branch = 1;
      type(logic [7:0]): branch = 2;
      default: branch = 3;
    endcase
  end
endmodule

module Top;
  typedef int alias_t;

  int number;
  logic [7:0] four_state;
  bit [7:0] two_state;

  bit same = type(number) == type(int);
  bit through_alias = type(alias_t) === type(number);
  bit byte_matches = type(byte) == type(bit signed [7:0]);
  bit state_differs = type(four_state) != type(two_state);
  bit sign_differs = type(byte) !== type(two_state);
  bit not_equal = 1'b1;
  bit not_identical = 1'b1;

  Judge #(.T(int)) of_int ();
  Judge #(.T(logic [7:0])) of_vector ();
  Judge #(.T(string)) of_string ();

  int in_a_procedure = 0;

  initial begin
    not_equal = type(number) != type(int);
    not_identical = type(number) === type(four_state);
    if (type(four_state) == type(two_state)) in_a_procedure = 1;
    else in_a_procedure = 2;
  end

  final begin
    if (same !== 1'b1) $fatal(1, "same was %b", same);
    if (through_alias !== 1'b1) $fatal(1, "through_alias was %b", through_alias);
    if (byte_matches !== 1'b1) $fatal(1, "byte_matches was %b", byte_matches);
    if (state_differs !== 1'b1) $fatal(1, "state_differs was %b", state_differs);
    if (sign_differs !== 1'b1) $fatal(1, "sign_differs was %b", sign_differs);
    if (not_equal !== 1'b0) $fatal(1, "not_equal was %b", not_equal);
    if (not_identical !== 1'b0) $fatal(1, "not_identical was %b", not_identical);
    if (in_a_procedure !== 2)
      $fatal(1, "in_a_procedure was %0d, expected 2", in_a_procedure);
    if (of_int.branch !== 1 || of_int.marked !== 1)
      $fatal(1, "int took branch %0d, marked %0d", of_int.branch, of_int.marked);
    if (of_vector.branch !== 2 || of_vector.marked !== 2)
      $fatal(1, "logic [7:0] took branch %0d, marked %0d", of_vector.branch,
             of_vector.marked);
    if (of_string.branch !== 3 || of_string.marked !== 2)
      $fatal(1, "string took branch %0d, marked %0d", of_string.branch,
             of_string.marked);
    $display("All checks passed");
  end
endmodule

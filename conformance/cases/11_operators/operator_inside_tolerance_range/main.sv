// A range written with a tolerance is the plain range LRM 11.4.13 defines
// from it: [A +/- B] is [A-B : A+B] and [A +%- B] is [A-T : A+T] with T the
// tolerance A*B/100.0, both of A's type, the two bounds swapped where they come
// out the other way round. A real tolerance is truncated, never rounded, where
// A is integral, and A may be any expression, a call included. A case inside
// item is a member of the same set (LRM 12.5.4).
module Top;
  int v;
  int a;
  int t;
  real r;
  logic [3:0] unknown_center;

  logic clause_real_low, clause_real_below, clause_real_high, clause_real_above;
  logic clause_int_low, clause_int_below, clause_int_high, clause_int_above;
  logic clause_neg_low, clause_neg_below, clause_neg_high, clause_neg_above;
  logic absolute_low, absolute_below, absolute_high, absolute_above;
  logic negative_tolerance_low, negative_tolerance_high;
  logic real_tolerance_truncated_low, real_tolerance_truncated_high;
  logic real_relative_in, real_relative_out;
  logic variable_operands_in, variable_operands_out;
  logic called_absolute, called_relative;
  logic unknown;
  int case_arm;

  function automatic int center();
    return 20;
  endfunction

  initial begin
    // The clause's own example: 25% of 7.0 is 1.75, of 7 truncated to 1.
    r = 5.25;  clause_real_low = r inside {[7.0 +%- 25]};
    r = 5.24;  clause_real_below = r inside {[7.0 +%- 25]};
    r = 8.75;  clause_real_high = r inside {[7.0 +%- 25]};
    r = 8.76;  clause_real_above = r inside {[7.0 +%- 25]};
    v = 6;     clause_int_low = v inside {[7 +%- 25]};
    v = 5;     clause_int_below = v inside {[7 +%- 25]};
    v = 8;     clause_int_high = v inside {[7 +%- 25]};
    v = 9;     clause_int_above = v inside {[7 +%- 25]};
    v = -8;    clause_neg_low = v inside {[-7 +%- 25]};
    v = -9;    clause_neg_below = v inside {[-7 +%- 25]};
    v = -6;    clause_neg_high = v inside {[-7 +%- 25]};
    v = -5;    clause_neg_above = v inside {[-7 +%- 25]};

    v = 97;    absolute_low = v inside {[100 +/- 3]};
    v = 96;    absolute_below = v inside {[100 +/- 3]};
    v = 103;   absolute_high = v inside {[100 +/- 3]};
    v = 104;   absolute_above = v inside {[100 +/- 3]};

    v = 97;    negative_tolerance_low = v inside {[100 +/- -3]};
    v = 103;   negative_tolerance_high = v inside {[100 +/- -3]};

    // 1.5 is truncated to 1, so the range is [6:8].
    v = 5;     real_tolerance_truncated_low = v inside {[7 +/- 1.5]};
    v = 9;     real_tolerance_truncated_high = v inside {[7 +/- 1.5]};

    r = 10.2;  real_relative_in = r inside {[10.0 +%- 2.5]};
    r = 10.3;  real_relative_out = r inside {[10.0 +%- 2.5]};

    a = 50; t = 5;
    v = 55;    variable_operands_in = v inside {[a +/- t]};
    v = 56;    variable_operands_out = v inside {[a +/- t]};

    v = 21;    called_absolute = v inside {[center() +/- 1]};
    v = 22;    called_relative = v inside {[center() +%- 10]};

    unknown_center = 4'bx;
    v = 3;     unknown = v inside {[unknown_center +/- 1]};

    v = 18;
    case (v) inside
      [center() +/- 1]: case_arm = 1;
      [center() +%- 10]: case_arm = 2;
      default: case_arm = 3;
    endcase
  end

  final begin
    if (clause_real_low !== 1'b1) $fatal(1, "5.25 inside [7.0 +%%- 25] was %b", clause_real_low);
    if (clause_real_below !== 1'b0) $fatal(1, "5.24 inside [7.0 +%%- 25] was %b", clause_real_below);
    if (clause_real_high !== 1'b1) $fatal(1, "8.75 inside [7.0 +%%- 25] was %b", clause_real_high);
    if (clause_real_above !== 1'b0) $fatal(1, "8.76 inside [7.0 +%%- 25] was %b", clause_real_above);
    if (clause_int_low !== 1'b1) $fatal(1, "6 inside [7 +%%- 25] was %b", clause_int_low);
    if (clause_int_below !== 1'b0) $fatal(1, "5 inside [7 +%%- 25] was %b", clause_int_below);
    if (clause_int_high !== 1'b1) $fatal(1, "8 inside [7 +%%- 25] was %b", clause_int_high);
    if (clause_int_above !== 1'b0) $fatal(1, "9 inside [7 +%%- 25] was %b", clause_int_above);
    if (clause_neg_low !== 1'b1) $fatal(1, "-8 inside [-7 +%%- 25] was %b", clause_neg_low);
    if (clause_neg_below !== 1'b0) $fatal(1, "-9 inside [-7 +%%- 25] was %b", clause_neg_below);
    if (clause_neg_high !== 1'b1) $fatal(1, "-6 inside [-7 +%%- 25] was %b", clause_neg_high);
    if (clause_neg_above !== 1'b0) $fatal(1, "-5 inside [-7 +%%- 25] was %b", clause_neg_above);
    if (absolute_low !== 1'b1) $fatal(1, "97 inside [100 +/- 3] was %b", absolute_low);
    if (absolute_below !== 1'b0) $fatal(1, "96 inside [100 +/- 3] was %b", absolute_below);
    if (absolute_high !== 1'b1) $fatal(1, "103 inside [100 +/- 3] was %b", absolute_high);
    if (absolute_above !== 1'b0) $fatal(1, "104 inside [100 +/- 3] was %b", absolute_above);
    if (negative_tolerance_low !== 1'b1)
      $fatal(1, "97 inside [100 +/- -3] was %b", negative_tolerance_low);
    if (negative_tolerance_high !== 1'b1)
      $fatal(1, "103 inside [100 +/- -3] was %b", negative_tolerance_high);
    if (real_tolerance_truncated_low !== 1'b0)
      $fatal(1, "5 inside [7 +/- 1.5] was %b", real_tolerance_truncated_low);
    if (real_tolerance_truncated_high !== 1'b0)
      $fatal(1, "9 inside [7 +/- 1.5] was %b", real_tolerance_truncated_high);
    if (real_relative_in !== 1'b1) $fatal(1, "10.2 inside [10.0 +%%- 2.5] was %b", real_relative_in);
    if (real_relative_out !== 1'b0) $fatal(1, "10.3 inside [10.0 +%%- 2.5] was %b", real_relative_out);
    if (variable_operands_in !== 1'b1) $fatal(1, "55 inside [a +/- t] was %b", variable_operands_in);
    if (variable_operands_out !== 1'b0) $fatal(1, "56 inside [a +/- t] was %b", variable_operands_out);
    if (called_absolute !== 1'b1) $fatal(1, "21 inside [20 +/- 1] was %b", called_absolute);
    if (called_relative !== 1'b1) $fatal(1, "22 inside [20 +%%- 10] was %b", called_relative);
    if (unknown !== 1'bx) $fatal(1, "3 inside [x +/- 1] was %b", unknown);
    if (case_arm != 2) $fatal(1, "case inside took item %0d, expected 2", case_arm);
    $display("All checks passed");
  end
endmodule

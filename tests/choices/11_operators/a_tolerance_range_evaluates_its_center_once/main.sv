// LRM 11.4.13 defines [A +/- B] and [A +%- B] by formulas that name A two and
// three times, and does not say how often A is evaluated. Lyra evaluates A once
// for each time the range is tested, in an inside expression and in a case
// inside item alike, so a center with a side effect has it once.
module Top;
  int v;
  int calls;
  int absolute_calls;
  int relative_calls;
  int case_calls;
  logic absolute_in, relative_in;
  int case_arm;

  function automatic int center();
    calls++;
    return 20;
  endfunction

  initial begin
    calls = 0;
    v = 21;
    absolute_in = v inside {[center() +/- 1]};
    absolute_calls = calls;

    calls = 0;
    v = 22;
    relative_in = v inside {[center() +%- 10]};
    relative_calls = calls;

    calls = 0;
    v = 18;
    case (v) inside
      [center() +/- 1]: case_arm = 1;
      [center() +%- 10]: case_arm = 2;
      default: case_arm = 3;
    endcase
    case_calls = calls;
  end

  final begin
    if (absolute_in !== 1'b1) $fatal(1, "21 inside [20 +/- 1] was %b", absolute_in);
    if (absolute_calls != 1)
      $fatal(1, "an absolute tolerance evaluated A %0d times, expected 1", absolute_calls);
    if (relative_in !== 1'b1) $fatal(1, "22 inside [20 +%%- 10] was %b", relative_in);
    if (relative_calls != 1)
      $fatal(1, "a relative tolerance evaluated A %0d times, expected 1", relative_calls);
    if (case_arm != 2) $fatal(1, "case inside took item %0d, expected 2", case_arm);
    if (case_calls != 2)
      $fatal(1, "case inside evaluated the two centers %0d times, expected 2", case_calls);
    $display("All checks passed");
  end
endmodule

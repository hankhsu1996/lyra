// @argv: +REAL=8.25 +EXP=1.5e2 +GEN=-0.125 +EMPTY=
//
// %e, %f and %g are among the format strings $value$plusargs converts a matched
// plusarg by, so the remainder of the match is read as a real number and stored
// in the variable given, whichever floating-point type it has; a match with no
// remainder stores zero (LRM 21.6). A letter may be written in either case and
// after a leading 0.
module Top;
  int matched_real;
  real rate;
  int matched_exp;
  real scaled;
  int matched_gen;
  shortreal short_rate;
  int matched_time;
  realtime moment;
  int matched_empty;
  real empty_rate;

  initial begin
    rate = 1.0;
    scaled = 1.0;
    short_rate = 1.0;
    moment = 1.0;
    empty_rate = 1.0;
    matched_real = $value$plusargs("REAL=%f", rate);
    matched_exp = $value$plusargs("EXP=%E", scaled);
    matched_gen = $value$plusargs("GEN=%g", short_rate);
    matched_time = $value$plusargs("REAL=%0F", moment);
    matched_empty = $value$plusargs("EMPTY=%f", empty_rate);
  end

  final begin
    if (matched_real === 0) $fatal(1, "REAL=%%f did not match +REAL=8.25");
    if (rate != 8.25) $fatal(1, "rate was %f, expected 8.25", rate);
    if (matched_exp === 0) $fatal(1, "EXP=%%E did not match +EXP=1.5e2");
    if (scaled != 150.0) $fatal(1, "scaled was %f, expected 150", scaled);
    if (matched_gen === 0) $fatal(1, "GEN=%%g did not match +GEN=-0.125");
    if (short_rate != -0.125)
      $fatal(1, "short_rate was %f, expected -0.125", short_rate);
    if (matched_time === 0) $fatal(1, "REAL=%%0F did not match +REAL=8.25");
    if (moment != 8.25) $fatal(1, "moment was %f, expected 8.25", moment);
    if (matched_empty === 0) $fatal(1, "EMPTY=%%f did not match +EMPTY=");
    if (empty_rate != 0.0)
      $fatal(1, "empty_rate was %f, expected 0", empty_rate);
    $display("All checks passed");
  end
endmodule

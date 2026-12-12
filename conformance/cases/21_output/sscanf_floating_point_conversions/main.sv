// %e, %f and %g each read a floating-point number -- an optional sign, digits
// holding at most one decimal point, then an optional exponent -- and store it
// in the variable given, whatever its kind: a real or a shortreal takes the
// number, a realtime is a real, and an integral variable takes it rounded to
// the nearest integer, as an assignment of it would (LRM 21.3.4.3, 6.12). A
// field width bounds how many characters the number takes, a number too large
// for a real is transferred as an infinity, and a field holding no digit
// matches nothing. $fscanf reads a file, and a format computed at run time, as
// $sscanf reads a literal one.
module Top;
  real fixed_point;
  real exponent;
  real general;
  shortreal narrow;
  realtime moment;
  int across_kinds;

  int rounded_up;
  int rounded_away;
  logic [7:0] rounded_negative;
  int into_integrals;

  real bounded;
  int after_bound;
  int with_width;

  real too_large;
  real too_negative;
  int out_of_range;

  real untouched;
  int no_digit;

  string computed;
  real from_computed;
  int with_computed;

  int fd;
  real from_file;
  int integral_from_file;
  int read_from_file;

  initial begin
    across_kinds = $sscanf("8.25 1.5e2 -0.125 3.5 2.5E-3", "%f %e %g %f %g",
                           fixed_point, exponent, general, narrow, moment);
    into_integrals = $sscanf("2.5 -2.5 -7.75", "%f %f %f", rounded_up,
                             rounded_away, rounded_negative);
    with_width = $sscanf("1.2345", "%3f%d", bounded, after_bound);
    out_of_range = $sscanf("1e400 -1e400", "%e %e", too_large, too_negative);
    untouched = 9.5;
    no_digit = $sscanf("-.e5", "%f", untouched);
    computed = {"%", "g"};
    with_computed = $sscanf("6.5", computed, from_computed);

    fd = $fopen("reals.txt", "w");
    $fwrite(fd, "7.75 4.5");
    $fclose(fd);
    fd = $fopen("reals.txt", "r");
    read_from_file = $fscanf(fd, "%f %e", from_file, integral_from_file);
    $fclose(fd);
  end

  final begin
    if (across_kinds !== 5)
      $fatal(1, "five conversions returned %0d, expected 5", across_kinds);
    if (fixed_point != 8.25)
      $fatal(1, "%%f of 8.25 was %f, expected 8.25", fixed_point);
    if (exponent != 150.0)
      $fatal(1, "%%e of 1.5e2 was %f, expected 150", exponent);
    if (general != -0.125)
      $fatal(1, "%%g of -0.125 was %f, expected -0.125", general);
    if (narrow != 3.5)
      $fatal(1, "%%f of 3.5 into a shortreal was %f, expected 3.5", narrow);
    if (moment != 0.0025)
      $fatal(1, "%%g of 2.5E-3 into a realtime was %f, expected 0.0025",
             moment);

    if (into_integrals !== 3)
      $fatal(1, "three conversions into integrals returned %0d, expected 3",
             into_integrals);
    if (rounded_up !== 3)
      $fatal(1, "%%f of 2.5 into an int was %0d, expected 3", rounded_up);
    if (rounded_away !== -3)
      $fatal(1, "%%f of -2.5 into an int was %0d, expected -3", rounded_away);
    if (rounded_negative !== 8'hf8)
      $fatal(1, "%%f of -7.75 into 8 bits was %h, expected f8",
             rounded_negative);

    if (with_width !== 2)
      $fatal(1, "a bounded field and the rest returned %0d, expected 2",
             with_width);
    if (bounded != 1.2)
      $fatal(1, "%%3f of 1.2345 was %f, expected 1.2", bounded);
    if (after_bound !== 345)
      $fatal(1, "the field after %%3f was %0d, expected 345", after_bound);

    if (out_of_range !== 2)
      $fatal(1, "two numbers past a real returned %0d, expected 2",
             out_of_range);
    if (too_large != 1.0e308 * 10.0)
      $fatal(1, "%%e of 1e400 was %f, expected an infinity", too_large);
    if (too_negative != -1.0e308 * 10.0)
      $fatal(1, "%%e of -1e400 was %f, expected a negative infinity",
             too_negative);

    if (no_digit !== 0)
      $fatal(1, "a field with no digit returned %0d, expected 0", no_digit);
    if (untouched != 9.5)
      $fatal(1, "the output of a field with no digit was %f, expected 9.5",
             untouched);

    if (with_computed !== 1 || from_computed != 6.5)
      $fatal(1, "a computed %%g returned %0d and read %f, expected 1 and 6.5",
             with_computed, from_computed);

    if (read_from_file !== 2)
      $fatal(1, "$fscanf of two reals returned %0d, expected 2",
             read_from_file);
    if (from_file != 7.75)
      $fatal(1, "$fscanf %%f of 7.75 was %f, expected 7.75", from_file);
    if (integral_from_file !== 5)
      $fatal(1, "$fscanf %%e of 4.5 into an int was %0d, expected 5",
             integral_from_file);
    $display("All checks passed");
  end
endmodule

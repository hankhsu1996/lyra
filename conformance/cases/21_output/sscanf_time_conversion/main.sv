// %t reads a floating-point number given in the unit `$timeformat` sets,
// rounds it to the precision `$timeformat` sets, and stores it counted in the
// time unit of the scope the call is written in, as the clause's own example
// reads "10.345" at a precision of two milliseconds into 10350000.0 in a scope
// of 1ns (LRM 21.3.4.3, 20.4.3). The same text read in a scope of another unit
// is counted in that unit, and an integral variable takes the count rounded to
// the nearest integer, as an assignment of it would (LRM 6.12). $fscanf reads
// a file as $sscanf reads a string.
`timescale 1ns / 100ps
module Top;
  realtime example;
  realtime negative;
  real exact;
  int counted;
  int matched;

  int fd;
  realtime from_file;
  int read_from_file;

  Micro micro ();

  initial begin
    $timeformat(-3, 2, " ms", 10);
    matched = $sscanf("10.345 -10.346 2.5 0.004", "%t %t %t %t", example,
                      negative, exact, counted);
    fd = $fopen("times.txt", "w");
    $fwrite(fd, "1.5");
    $fclose(fd);
    fd = $fopen("times.txt", "r");
    read_from_file = $fscanf(fd, "%t", from_file);
    $fclose(fd);
    #1 micro.read_time();
  end

  final begin
    if (matched !== 4)
      $fatal(1, "four time conversions returned %0d, expected 4", matched);
    if (example != 10350000.0)
      $fatal(1, "%%t of 10.345 was %f, expected 10350000", example);
    if (negative != -10350000.0)
      $fatal(1, "%%t of -10.346 was %f, expected -10350000", negative);
    if (exact != 2500000.0)
      $fatal(1, "%%t of 2.5 was %f, expected 2500000", exact);
    if (counted !== 0)
      $fatal(1, "%%t of 0.004 into an int was %0d, expected 0", counted);
    if (read_from_file !== 1 || from_file != 1500000.0)
      $fatal(1, "$fscanf %%t of 1.5 returned %0d and read %f", read_from_file,
             from_file);
    if (micro.matched !== 2)
      $fatal(1, "two time conversions in 1us returned %0d, expected 2",
             micro.matched);
    if (micro.in_microseconds != 10350.0)
      $fatal(1, "%%t of 10.345 in a scope of 1us was %f, expected 10350",
             micro.in_microseconds);
    if (micro.rounded !== 10)
      $fatal(1, "%%t of 0.005 into an int in 1us was %0d, expected 10",
             micro.rounded);
    $display("All checks passed");
  end
endmodule

`timescale 1us / 1ns
module Micro;
  realtime in_microseconds;
  int rounded;
  int matched;

  task read_time;
    matched = $sscanf("10.345 0.005", "%t %t", in_microseconds, rounded);
  endtask
endmodule

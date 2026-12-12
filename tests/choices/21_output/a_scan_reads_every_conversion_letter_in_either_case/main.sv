// The scan clause names an upper-case letter for %h, %d, %o, %b, %c, %u, %z and
// %s alone, and leaves the results of a conversion letter it does not list to
// the tool (LRM 21.3.4.3). Lyra reads %X, %F, %E, %G, %T, %V and %M as the
// lower-case letter, as the display tasks write every letter in either case
// (LRM 21.2.1). A field width bounds a field of characters, and %m reads none,
// so Lyra lets %m take a width and reads nothing either way.
`timescale 1ns / 1ns
module Top;
  int hexadecimal;
  real fixed_point;
  real exponent;
  real general;
  realtime moment;
  logic strength;
  string path;
  string bounded_path;
  int matched;
  int with_width;

  initial begin
    $timeformat(-9, 0, "", 10);
    matched = $sscanf("ab 1.5 2.5 3.5 4 St1", "%X %F %E %G %T %V %M",
                      hexadecimal, fixed_point, exponent, general, moment,
                      strength, path);
    with_width = $sscanf("unread", "%3m", bounded_path);
  end

  final begin
    if (matched !== 6)
      $fatal(1, "six upper-case conversions and a %%M returned %0d, expected 6",
             matched);
    if (hexadecimal !== 32'hab)
      $fatal(1, "%%X of ab was %h, expected ab", hexadecimal);
    if (fixed_point != 1.5 || exponent != 2.5 || general != 3.5)
      $fatal(1, "%%F %%E %%G read %f %f %f, expected 1.5 2.5 3.5", fixed_point,
             exponent, general);
    if (moment != 4.0) $fatal(1, "%%T of 4 was %f, expected 4", moment);
    if (strength !== 1'b1) $fatal(1, "%%V of St1 was %b, expected 1", strength);
    if (path != "Top") $fatal(1, "%%M read '%s', expected 'Top'", path);
    if (with_width !== 0 || bounded_path != "Top")
      $fatal(1, "%%3m returned %0d and read '%s'", with_width, bounded_path);
    $display("All checks passed");
  end
endmodule

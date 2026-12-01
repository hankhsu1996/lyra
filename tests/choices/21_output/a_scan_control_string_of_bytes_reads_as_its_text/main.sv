// The control string $sscanf and $fscanf take is an expression of string or
// integral type (LRM 21.3.4.3), and the clause says nothing of an unpacked
// array of bytes, which the front end accepts there. Lyra reads one as the
// format string $sformat takes from such an array reads (LRM 21.3.3): the
// string its characters make, which holds no zero character (LRM 6.16), so a
// zero element is no part of the format.
module Top;
  byte fixed_format[0:3];
  byte dynamic_format[];
  int from_fixed;
  int from_dynamic;
  int first;
  int second;

  initial begin
    fixed_format = '{"%", "d", 8'h00, 8'h00};
    dynamic_format = '{"<", "%", "d", ">"};
    from_fixed = $sscanf("12", fixed_format, first);
    from_dynamic = $sscanf("<34>", dynamic_format, second);

    if (from_fixed !== 1 || first !== 12)
      $fatal(1, "a fixed-size format returned %0d and read %0d, expected 1 and 12",
             from_fixed, first);
    if (from_dynamic !== 1 || second !== 34)
      $fatal(1, "a dynamic format returned %0d and read %0d, expected 1 and 34",
             from_dynamic, second);
    $display("All checks passed");
  end
endmodule

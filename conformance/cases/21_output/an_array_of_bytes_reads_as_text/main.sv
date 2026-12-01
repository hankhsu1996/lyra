// An unpacked array of bytes of any kind reads as text, its characters ordered
// from the left bound to the right bound: under %s (LRM 21.2.1.7), given with
// no format specification at all (LRM 21.2.1.1), and as the format string of
// $sformat or $sformatf (LRM 21.3.3), whether the format is written in the call
// or computed. Under %s an array prints as a packed value holding the same
// character codes does, so a zero element before the first character prints
// nothing and one after it a space; %p still prints its assignment pattern.
// A format string is a string, which holds no zero character (LRM 6.16).
module Top;
  byte fixed[0:5];
  byte unsigned unsigned_fixed[0:1];
  byte dynamic[];
  byte queued[$];
  byte fixed_format[0:3];
  byte dynamic_format[];

  string under_s;
  string unsigned_under_s;
  string dynamic_under_s;
  string queued_under_s;
  string widened;
  string with_no_format;
  string dynamic_with_no_format;
  string computed_s;
  string computed_p;
  string from_fixed_format;
  string from_dynamic_format;
  string computed;

  initial begin
    fixed = '{8'h00, "a", 8'h00, "b", 8'h00, 8'h00};
    unsigned_fixed = '{"o", "k"};
    dynamic = '{8'h00, "c", 8'h00, "d", 8'h00};
    queued = '{"e", 8'h00, "f"};
    fixed_format = '{"%", "0", "d", 8'h00};
    dynamic_format = '{"<", "%", "0", "d", ">"};

    under_s = $sformatf("[%s]", fixed);
    unsigned_under_s = $sformatf("[%s]", unsigned_fixed);
    dynamic_under_s = $sformatf("[%s]", dynamic);
    queued_under_s = $sformatf("[%s]", queued);
    widened = $sformatf("[%6s]", unsigned_fixed);
    $swrite(with_no_format, fixed);
    $swrite(dynamic_with_no_format, dynamic);
    computed = "[%s]";
    computed_s = $sformatf(computed, queued);
    computed = "%p";
    computed_p = $sformatf(computed, unsigned_fixed);
    from_fixed_format = $sformatf(fixed_format, 7);
    $sformat(from_dynamic_format, dynamic_format, 42);

    if (under_s != "[a b  ]")
      $fatal(1, "%%s of a fixed-size array was '%s', expected '[a b  ]'",
             under_s);
    if (unsigned_under_s != "[ok]")
      $fatal(1, "%%s of unsigned bytes was '%s', expected '[ok]'",
             unsigned_under_s);
    if (dynamic_under_s != "[c d ]")
      $fatal(1, "%%s of a dynamic array was '%s', expected '[c d ]'",
             dynamic_under_s);
    if (queued_under_s != "[e f]")
      $fatal(1, "%%s of a queue was '%s', expected '[e f]'", queued_under_s);
    if (widened != "[    ok]")
      $fatal(1, "%%6s of an array was '%s', expected '[    ok]'", widened);
    if (with_no_format != "a b  ")
      $fatal(1, "a fixed-size array with no format was '%s', expected 'a b  '",
             with_no_format);
    if (dynamic_with_no_format != "c d ")
      $fatal(1, "a dynamic array with no format was '%s', expected 'c d '",
             dynamic_with_no_format);
    if (computed_s != "[e f]")
      $fatal(1, "a computed %%s was '%s', expected '[e f]'", computed_s);
    if (computed_p != "'{111, 107}")
      $fatal(1, "a computed %%p was '%s', expected '{111, 107}", computed_p);
    if (from_fixed_format != "7")
      $fatal(1, "a fixed-size format array gave '%s', expected '7'",
             from_fixed_format);
    if (from_dynamic_format != "<42>")
      $fatal(1, "a dynamic format array gave '%s', expected '<42>'",
             from_dynamic_format);
    $display("All checks passed");
  end
endmodule

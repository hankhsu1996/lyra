// A scan returns "the number of successfully matched and assigned input items"
// (LRM 21.3.4.3), and %m writes its output from the place the call is written
// in, reading no item of the input. Lyra counts it as no input item, as C
// counts no %n (C17 7.21.6.2), so it adds nothing to the count, and the input
// ending after it is still the input ending before the first conversion.
module Top;
  string path;
  int value;
  int with_decimal;
  int alone;
  int before_end;

  initial begin
    with_decimal = $sscanf("42", "%m %d", path, value);
    alone = $sscanf("unread", "%m", path);
    value = 7;
    before_end = $sscanf("", "%m%d", path, value);

    if (with_decimal !== 1)
      $fatal(1, "%%m and a decimal returned %0d, expected 1", with_decimal);
    if (alone !== 0)
      $fatal(1, "%%m alone returned %0d, expected 0", alone);
    if (before_end !== -1 || path != "Top" || value !== 7)
      $fatal(1, "%%m before an empty input returned %0d, read '%s' and %0d",
             before_end, path, value);
    $display("All checks passed");
  end
endmodule

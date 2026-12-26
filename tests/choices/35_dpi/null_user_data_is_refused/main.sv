// LRM Annex H.9.3 makes it illegal to pass svPutUserData a null pointer for the
// data, and has the function return -1 for all error cases, but then only
// suggests that null data not be used, which leaves open whether a tool finds
// it. Nor does it say what becomes of data the key already had. Lyra answers -1
// and leaves what was put before, so a caller that reads the answer learns of
// its mistake and loses nothing.
module Top;
  import "DPI-C" context function int put_null_first();
  import "DPI-C" context function int put_null_over_data();

  int first = -1;
  int over_data = -1;

  initial begin
    first = put_null_first();
    over_data = put_null_over_data();
    if (first !== 1)
      $fatal(1, "null data for a new key was not refused");
    if (over_data !== 1)
      $fatal(1, "null data for a key in use was not refused");
    $display("All checks passed");
  end
endmodule

// %s reads a value as a sequence of 8-bit codes and never prints its leading
// zeros (LRM 21.2.1.7). Of a zero byte after the first character the clause
// says nothing, and of an unknown or high-impedance bit nothing either. Lyra
// writes such a byte as the character whose code is zero, for a packed value
// and an unpacked array of bytes alike, under %s and with no format at all: an
// integral variable the text is written to holds it, and a string drops it (LRM
// 6.16, 21.3.3). An unknown bit reads as the zero a 2-state reading of it gives
// (LRM 6.11.2), the other bits of its byte as they are. A format given as an
// array of bytes is the string its bytes make, which holds no zero character.
module Top;
  logic [15:0] zero_last;
  logic [23:0] unknown_first;
  logic [23:0] high_impedance_first;
  logic [15:0] unknown_in_each;
  byte fixed[0:5];
  byte dynamic[];
  byte queued[$];
  byte zero_in_format[0:3];

  bit [39:0] constant_kept;
  bit [39:0] variable_kept;
  bit [55:0] array_kept;
  bit [55:0] array_kept_with_no_format;
  bit [55:0] queue_kept_computed;
  string computed;
  string text;

  task automatic expect_text(string what, string got, string wanted);
    if (got != wanted || got.len() !== wanted.len())
      $fatal(1, "%s gave '%s', expected '%s'", what, got, wanted);
  endtask

  initial begin
    zero_last = 16'h41_00;
    unknown_first = {8'hxx, "ab"};
    high_impedance_first = {8'hzz, "ab"};
    unknown_in_each = 16'b0100_001x_0100_z011;
    fixed = '{8'h00, "a", 8'h00, "b", 8'h00, 8'h00};
    dynamic = '{8'h00, "c", 8'h00, "d", 8'h00};
    queued = '{"e", 8'h00, "f"};
    zero_in_format = '{"%", "0", "d", 8'h00};

    $sformat(constant_kept, "[%s]", 16'h41_00);
    if (constant_kept !== 40'h00_5b_41_00_5d)
      $fatal(1, "a constant's zero byte gave %h, expected 005b41005d",
             constant_kept);
    $sformat(variable_kept, "[%s]", zero_last);
    if (variable_kept !== 40'h00_5b_41_00_5d)
      $fatal(1, "a variable's zero byte gave %h, expected 005b41005d",
             variable_kept);
    $sformat(array_kept, "[%s]", fixed);
    if (array_kept !== 56'h5b_61_00_62_00_00_5d)
      $fatal(1, "%%s of a fixed-size array wrote %h, expected 5b61006200005d",
             array_kept);
    $swrite(array_kept_with_no_format, fixed);
    if (array_kept_with_no_format !== 56'h00_00_61_00_62_00_00)
      $fatal(1, "an array with no format wrote %h, expected 00006100620000",
             array_kept_with_no_format);
    computed = "[%4s]";
    $sformat(queue_kept_computed, computed, queued);
    if (queue_kept_computed !== 56'h00_5b_20_65_00_66_5d)
      $fatal(1, "a computed %%4s of a queue wrote %h, expected 005b206500665d",
             queue_kept_computed);

    expect_text("a constant's zero byte", $sformatf("[%s]", 16'h41_00), "[A]");
    expect_text("a fixed-size array", $sformatf("[%s]", fixed), "[ab]");
    expect_text("a dynamic array", $sformatf("[%s]", dynamic), "[cd]");
    $swrite(text, dynamic);
    expect_text("a dynamic array with no format", text, "cd");
    computed = "[%s]";
    expect_text("a queue under a computed %s", $sformatf(computed, queued),
                "[ef]");

    expect_text("bytes with an unknown bit",
                $sformatf("[%s]", unknown_in_each), "[BC]");
    expect_text("an unknown first byte", $sformatf("[%s]", unknown_first),
                "[ab]");
    expect_text("a high-impedance first byte",
                $sformatf("[%s]", high_impedance_first), "[ab]");

    expect_text("a format ending in a zero byte",
                $sformatf(zero_in_format, 7), "7");
    $display("All checks passed");
  end
endmodule

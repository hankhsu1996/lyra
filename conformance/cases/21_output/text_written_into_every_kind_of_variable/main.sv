// A system task or function that writes text into a variable it is given writes
// it by the rules for assigning a string literal to that variable (LRM 5.9,
// 21.3.3, 21.3.4.2, 21.3.4.3): a string takes the characters, an integral
// variable takes them right-justified, zero-filled or cut on its left, and an
// unpacked array of bytes takes them from its left bound. So whichever of them
// writes "hey", the variable then holds what `v = "hey"` gives it, whatever it
// held before. A line read into a variable shorter than it stops where the
// variable is full, so that one is not asked of a variable of two bytes.
module Into #(
    parameter type T = string,
    parameter string NAME = "",
    parameter bit HOLDS_THE_LINE = 1
);
  T v;
  T assigned;
  T earlier;
  int fd;
  int count;

  function automatic void check(string writer);
    if (v != assigned)
      $fatal(1, "%s into %s gave %p, expected %p", writer, NAME, v, assigned);
    v = earlier;
  endfunction

  initial begin
    assigned = "hey";
    earlier = "zzzz";
    v = earlier;

    $sformat(v, "%s%c", "he", "y");
    check("$sformat");
    $swrite(v, "h", "ey");
    check("$swrite");
    count = $sscanf(" hey you", "%s", v);
    if (count !== 1) $fatal(1, "$sscanf into %s returned %0d", NAME, count);
    check("$sscanf");

    fd = $fopen({"text_", NAME, ".txt"}, "w");
    $fwrite(fd, "hey");
    $fclose(fd);
    fd = $fopen({"text_", NAME, ".txt"}, "r");
    count = $fscanf(fd, "%s", v);
    if (count !== 1) $fatal(1, "$fscanf into %s returned %0d", NAME, count);
    check("$fscanf");
    $fclose(fd);

    if (HOLDS_THE_LINE) begin
      fd = $fopen({"text_", NAME, ".txt"}, "r");
      count = $fgets(v, fd);
      if (count !== 3) $fatal(1, "$fgets into %s returned %0d", NAME, count);
      check("$fgets");
      $fclose(fd);
    end
  end
endmodule

module Top;
  typedef struct packed {
    logic [7:0] first;
    logic [15:0] rest;
  } packed_t;
  typedef byte fixed_t[5];
  typedef byte descending_t[3:0];
  typedef byte sized_t[];
  typedef byte queue_t[$];

  Into #(.T(string), .NAME("string")) i_string ();
  Into #(.T(bit [23:0]), .NAME("exact")) i_exact ();
  Into #(.T(logic [99:0]), .NAME("wide")) i_wide ();
  Into #(.T(bit [26:0]), .NAME("partial_byte")) i_partial_byte ();
  Into #(.T(bit [15:0]), .NAME("narrow"), .HOLDS_THE_LINE(0)) i_narrow ();
  Into #(.T(packed_t), .NAME("packed_struct")) i_packed_struct ();
  Into #(.T(fixed_t), .NAME("fixed")) i_fixed ();
  Into #(.T(descending_t), .NAME("descending")) i_descending ();
  Into #(.T(sized_t), .NAME("sized")) i_sized ();
  Into #(.T(queue_t), .NAME("queue")) i_queue ();

  // Several variables joined are written as the one vector they make, or, in an
  // assignment pattern of an unpacked array, as the array they make (LRM
  // 10.9.1).
  typedef byte three_t[3];
  byte left;
  byte middle;
  byte right;
  logic [7:0] first;
  logic [15:0] rest;
  int fd;
  int count;

  initial begin
    #1;
    $sformat({first, rest}, "hey");
    if (first !== "h" || rest !== "ey")
      $fatal(1, "$sformat into a concatenation gave %h %h", first, rest);
    $sformat(three_t'{left, middle, right}, "hey");
    if (left !== "h" || middle !== "e" || right !== "y")
      $fatal(1, "$sformat into an assignment pattern gave %h %h %h", left,
             middle, right);
    first = 0;
    rest = 0;
    fd = $fopen("text_string.txt", "r");
    count = $fgets({first, rest}, fd);
    $fclose(fd);
    if (count !== 3 || first !== "h" || rest !== "ey")
      $fatal(1, "$fgets into a concatenation gave %0d, %h %h", count, first,
             rest);
    $display("All checks passed");
  end
endmodule

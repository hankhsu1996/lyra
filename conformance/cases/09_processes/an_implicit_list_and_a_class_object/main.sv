// "References to class objects and method calls of class objects do not add
// anything to the sensitivity list of an always_comb" (LRM 9.2.2.2.1), so one
// that reads a member through a handle does not run again as another object is
// assigned to the handle, nor as the member is written; what else it reads
// runs it, and it reads the object the handle then names. An always @* has no
// such exception: "All net and variable identifiers that appear in the
// statement will be automatically added to the event expression" (LRM 9.4.2.2),
// and an event expression follows a member through its handle (LRM 9.4.2), so
// both run it.
module Top;
  class Item;
    int x;
    function new(int x);
      this.x = x;
    endfunction
  endclass

  Item held;
  Item other;
  int offset = 0;
  int comb_sum;
  int star_sum;

  always_comb comb_sum = (held == null ? 0 : held.x) + offset;
  always @* star_sum = (held == null ? 0 : held.x) + offset;

  initial begin
    held = new(1);
    #1 offset = 10;
    #1;
    if (comb_sum !== 11) $fatal(1, "comb_sum is %0d, expected 11", comb_sum);
    if (star_sum !== 11) $fatal(1, "star_sum is %0d, expected 11", star_sum);

    held.x = 2;
    #1;
    if (comb_sum !== 11)
      $fatal(1, "a write of the member moved comb_sum to %0d", comb_sum);
    if (star_sum !== 12)
      $fatal(1, "a write of the member left star_sum at %0d, expected 12", star_sum);

    other = new(3);
    held = other;
    #1;
    if (comb_sum !== 11)
      $fatal(1, "another object moved comb_sum to %0d", comb_sum);
    if (star_sum !== 13)
      $fatal(1, "another object left star_sum at %0d, expected 13", star_sum);

    offset = 20;
    #1;
    if (comb_sum !== 23) $fatal(1, "comb_sum is %0d, expected 23", comb_sum);
    if (star_sum !== 23) $fatal(1, "star_sum is %0d, expected 23", star_sum);
    $display("All checks passed");
  end
endmodule

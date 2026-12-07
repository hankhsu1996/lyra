// A formatting task's arguments are evaluated and then written (LRM 21.2.1),
// and an object stays while anything may still reach it (LRM 8.29). So an
// argument read off an object only the argument's own call returns -- a
// property, an element of a queue property, a wide packed property -- is
// written as the object held it, whatever the arguments beside it run, and
// so is a string a call returns. Each form is written by `$sformatf`,
// `$swrite` and `$display`, beside an argument whose call has a side effect.
module Top;
  class Holder;
    string name;
    int numbers [$];
    bit [299:0] wide;
  endclass

  int count;

  function automatic int side();
    count = count + 1;
    return count;
  endfunction

  function automatic Holder made(string name);
    made = new;
    made.name = {name, " held long enough to own its storage"};
    made.numbers = '{5, 6, 7};
    made.wide = {10{30'h2a}};
  endfunction

  function automatic string text(string name);
    return {name, " returned long enough to own its storage"};
  endfunction

  initial begin
    string s;

    s = $sformatf("%s %0d", made("property").name, side());
    if (s != "property held long enough to own its storage 1")
      $fatal(1, "a property formatted as '%s'", s);

    $swrite(s, "%s %0d", made("written").name, side());
    if (s != "written held long enough to own its storage 2")
      $fatal(1, "a property written as '%s'", s);

    s = $sformatf("%0d %0d", made("element").numbers[1], side());
    if (s != "6 3") $fatal(1, "an element formatted as '%s'", s);

    s = $sformatf("%h %0d", made("wide").wide, side());
    if (s != $sformatf("%h 4", 300'({10{30'h2a}})))
      $fatal(1, "a wide property formatted as '%s'", s);

    s = $sformatf("%s %0d", text("string"), side());
    if (s != "string returned long enough to own its storage 5")
      $fatal(1, "a returned string formatted as '%s'", s);

    $display("%s %0d", made("displayed").name, side());
    if (count !== 6) $fatal(1, "the side effects ran %0d times", count);

    $display("All checks passed");
  end
endmodule

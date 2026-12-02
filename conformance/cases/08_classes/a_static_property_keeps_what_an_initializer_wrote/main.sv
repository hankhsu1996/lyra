// A class's static property is a static variable (LRM 8.9), which holds its
// type's value from the start and keeps what is written to it (LRM 6.8, Table
// 6-7). Every static variable's initializer runs before any procedure starts
// (LRM 10.5), in no order the standard fixes, and any of them may reach a
// property of a class another instance declares through that instance's
// subroutine. So a property no initializer of its own sets keeps what such an
// initializer wrote, and one nothing writes reads as its type's value, whichever
// instance's initializers run first.
//
// The writer stands in an instance declared before the class's, and in the
// class's parent; the reader in an instance declared before it. The properties
// are an integral, a class handle and a queue.
module Holder;
  class Kept;
    static int count;
    static Kept made;
    static int values[$];
  endclass

  function automatic int Write(input int count);
    Kept::count = count;
    Kept::made = new;
    Kept::values.push_back(count);
    return 1;
  endfunction

  function automatic int Count();
    return Kept::count;
  endfunction
  function automatic bit Made();
    return Kept::made != null;
  endfunction
  function automatic int Values();
    return Kept::values.size();
  endfunction
endmodule

module Writer;
  int done = Top.ahead.Write(5);
endmodule

// Reads what `Top.unwritten` holds before anything of it is written.
module Reader;
  int count = Top.unwritten.Count();
  bit made = Top.unwritten.Made();
  int values = Top.unwritten.Values();
endmodule

module Top;
  int parent_done = child.Write(7);

  Writer writer ();
  Reader reader ();
  Holder ahead ();
  Holder child ();
  Holder unwritten ();

  int failed = 0;
  function automatic void Expect(input int got, input int want,
                                 input string what);
    if (got !== want) begin
      $display("%s is %0d, expected %0d", what, got, want);
      failed = failed + 1;
    end
  endfunction

  initial begin
    Expect(ahead.Count(), 5, "an integral an earlier instance wrote");
    Expect(ahead.Made(), 1, "a handle an earlier instance assigned");
    Expect(ahead.Values(), 1, "a queue an earlier instance grew");
    Expect(child.Count(), 7, "an integral the parent wrote");
    Expect(child.Made(), 1, "a handle the parent assigned");
    Expect(child.Values(), 1, "a queue the parent grew");
    Expect(reader.count, 0, "an integral read before it is written");
    Expect(reader.made, 0, "a handle read before it is assigned");
    Expect(reader.values, 0, "a queue read before it grows");
    if (failed != 0) $fatal(1, "%0d checks failed", failed);
    $display("All checks passed");
  end
endmodule

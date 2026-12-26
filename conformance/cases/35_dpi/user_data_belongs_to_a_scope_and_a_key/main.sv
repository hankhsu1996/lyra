// svPutUserData keeps a pointer for a scope and a key, and svGetUserData gives
// it back to whoever asks with both (LRM Annex H.9.3): another import of the
// scope, at a later time, or foreign code that found the scope by its name. A
// key nothing was put under, in that scope, answers a null pointer, and so does
// the same key in another instance, while two keys of one scope hold a pointer
// each. An import may put data for a scope other than its own. A module,
// program, interface or generate scope is found by its full name, and a name
// no scope has finds a null one.
module Child;
  import "DPI-C" context function int store(input int which);
  import "DPI-C" context function int fetch();
  import "DPI-C" context function int store_by_another_key(input int which);
  import "DPI-C" context function int fetch_by_another_key();
endmodule

interface Ifc;
  import "DPI-C" context function int fetch();
endinterface

program Prog;
  import "DPI-C" context function int fetch();
endprogram

module Top;
  import "DPI-C" context function int fetch();
  import "DPI-C" context function int fetch_from(input string scope);
  import "DPI-C" context function int store_in(
      input string scope, input int which);
  import "DPI-C" context function int is_found_by_name(input string scope);
  import "DPI-C" context function int is_no_scope(input string scope);
  import "DPI-C" context function int refuses_a_null_scope();

  Child u1 ();
  Child u2 ();
  Ifc ifc ();
  Prog prog ();
  for (genvar g = 0; g < 2; g++) begin : gen
    import "DPI-C" context function int fetch();
  end

  function automatic void check(string what, int got, int want);
    if (got !== want) $fatal(1, "%s was %0d, expected %0d", what, got, want);
  endfunction

  // What is fetched is the number of the object found, or -1 for none.
  initial begin
    check("before any was put", u1.fetch(), -1);
    check("a put", u1.store(1), 0);
    check("another import of the scope", u1.fetch(), 1);
    check("another key", u1.fetch_by_another_key(), -1);
    check("another instance", u2.fetch(), -1);
    check("the enclosing scope", fetch(), -1);
    check("a put in the other instance", u2.store(2), 0);
    check("the first instance's still", u1.fetch(), 1);
    check("the other instance's", u2.fetch(), 2);
    #5;
    check("at a later time", u1.fetch(), 1);
    check("through a handle found by name", fetch_from("Top.u1"), 1);
    check("a put under another key", u1.store_by_another_key(3), 0);
    check("what is under that key", u1.fetch_by_another_key(), 3);
    check("what is under the first key", u1.fetch(), 1);

    check("a put in an interface", store_in("Top.ifc", 3), 0);
    check("a put in a program", store_in("Top.prog", 2), 0);
    check("a put in a generate block", store_in("Top.gen[1]", 3), 0);
    check("the interface's", ifc.fetch(), 3);
    check("the program's", fetch_from("Top.prog"), 2);
    check("the generate block's", gen[1].fetch(), 3);
    check("the other generate block's", gen[0].fetch(), -1);

    check("the top by its name", is_found_by_name("Top"), 1);
    check("an instance by its name", is_found_by_name("Top.u1"), 1);
    check("an interface by its name", is_found_by_name("Top.ifc"), 1);
    check("a program by its name", is_found_by_name("Top.prog"), 1);
    check("a generate block by its name", is_found_by_name("Top.gen[1]"), 1);
    check("an absent instance", is_no_scope("Top.absent"), 1);
    check("an absent top", is_no_scope("Absent"), 1);
    check("a block out of range", is_no_scope("Top.gen[7]"), 1);
    check("an empty name", is_no_scope(""), 1);
    check("a null scope", refuses_a_null_scope(), 1);
    $display("All checks passed");
  end
endmodule

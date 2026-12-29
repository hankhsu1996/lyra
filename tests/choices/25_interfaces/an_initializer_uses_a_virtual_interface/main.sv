// A variable's initializer may use a component through a virtual interface, and
// means there what it means in a procedure. LRM 25.9 allows the components of a
// virtual interface in procedural statements only, and names continuous
// assignments and sensitivity lists as the places they may not stand; LRM 10.5
// calls an initializer a special case of procedural assignment, and no
// continuous assignment, though one outside a procedure is written in no
// procedural statement. So the standard does not settle whether the text is
// allowed. The front end accepts it, and Lyra evaluates it as any initializer:
// once, before any procedure starts, and after the initializers written ahead
// of it in its scope and those of the scopes around it. This case holds Lyra to
// that for an interface's own function, an import, an import with a default to
// evaluate, and a `context` import.
interface Bus;
  import "DPI-C" function int add(input int a, input int b);
  import "DPI-C" add = function int add_next(input int a, input int b = next());
  import "DPI-C" context function string where_am_i();

  int asked;

  function int next();
    asked++;
    return asked;
  endfunction
endinterface

module Top;
  Bus one ();
  Bus two ();

  int indexed;
  function int next_index();
    indexed++;
    return 1;
  endfunction

  virtual Bus held = two;
  virtual Bus several[2] = '{one, two};
  virtual Bus none;

  int of_a_method = held.next();
  int of_an_import = held.add(3, 4);
  int of_a_default = held.add_next(10);
  string of_a_context = held.where_am_i();
  string of_an_element = several[next_index()].where_am_i();
  int of_a_nested_call = held.add(held.add_next(20), several[0].add_next(30));
  int of_a_choice = none == null ? held.add(5, 6) : none.add(5, 6);
  int of_a_pattern[] = '{held.add(1, 2), several[0].add(3, 4)};

  if (1) begin : generated
    string of_a_generate = several[0].where_am_i();
  end

  initial begin
    static string of_a_static = held.where_am_i();
    automatic string of_an_automatic = several[0].where_am_i();

    if (of_a_method !== 1) $fatal(1, "a method answered %0d, expected 1", of_a_method);
    if (of_an_import !== 7) $fatal(1, "an import answered %0d, expected 7", of_an_import);
    if (of_a_default !== 12) $fatal(1, "a default gave %0d, expected 12", of_a_default);
    if (of_a_context != "Top.two")
      $fatal(1, "a context import ran in '%s', expected 'Top.two'", of_a_context);
    if (of_an_element != "Top.two")
      $fatal(1, "an element's import ran in '%s', expected 'Top.two'", of_an_element);
    if (indexed !== 1) $fatal(1, "an element's index was evaluated %0d times", indexed);
    if (of_a_nested_call !== 54)
      $fatal(1, "a call in an argument gave %0d, expected 54", of_a_nested_call);
    if (two.asked !== 3 || one.asked !== 1)
      $fatal(1, "defaults were evaluated %0d and %0d times, expected 3 and 1",
             two.asked, one.asked);
    if (of_a_choice !== 11) $fatal(1, "the arm chosen gave %0d, expected 11", of_a_choice);
    if (of_a_pattern.size() !== 2 || of_a_pattern[0] !== 3 || of_a_pattern[1] !== 7)
      $fatal(1, "an array was initialized as %p", of_a_pattern);
    if (generated.of_a_generate != "Top.one")
      $fatal(1, "a generate block's import ran in '%s', expected 'Top.one'",
             generated.of_a_generate);
    if (of_a_static != "Top.two")
      $fatal(1, "a static local's import ran in '%s', expected 'Top.two'", of_a_static);
    if (of_an_automatic != "Top.one")
      $fatal(1, "an automatic local's import ran in '%s', expected 'Top.one'", of_an_automatic);
    $display("All checks passed");
  end
endmodule

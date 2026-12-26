// A string crosses to an import as a pointer to characters ending in a null
// one, and comes back as another pointer (LRM Annex H.8.10). What the design
// holds after the call is a copy of the characters, so a later call that
// reuses the foreign buffer changes nothing already returned, and the storage
// the foreign side allocated stays its own (Annex H.6.6). An inout string the
// foreign side leaves alone keeps its value, and one it replaces wakes what
// waits on the variable, as any assignment does (LRM 9.4.2).
module Top;
  import "DPI-C" function int is_same(input string s, input string wanted);
  import "DPI-C" function int length(input string s);
  import "DPI-C" function void number_text(input int n, output string s);
  import "DPI-C" function void two_texts(output string a, output string b);
  import "DPI-C" function void allocated_text(output string s);
  import "DPI-C" function int allocated_text_is_intact();
  import "DPI-C" function int keep(inout string s);
  import "DPI-C" function void bracket(inout string s);
  import "DPI-C" function string numbered(input int n);
  import "DPI-C" task exchange(
      input string i, output string o, inout string io);

  string s, a, b, first, second, longer, watched;
  int changes;

  always @(watched) changes++;

  function automatic void check_text(string what, string got, string want);
    if (got != want)
      $fatal(1, "%s was '%s', expected '%s'", what, got, want);
  endfunction

  function automatic void check(string what, int got, int want);
    if (got !== want) $fatal(1, "%s was %0d, expected %0d", what, got, want);
  endfunction

  initial begin
    s = "hello";
    check("an input from a variable", is_same(s, "hello"), 1);
    check_text("the actual after an input", s, "hello");
    check("an input from an expression",
          is_same({s, " ", "world"}, "hello world"), 1);
    a = "";
    check("the length of an empty input", length(a), 0);
    for (int i = 0; i < 300; i++) longer = {longer, "x"};
    check("the length of a long input", length(longer), 300);

    number_text(1, first);
    number_text(22, second);
    check_text("the first output", first, "out-1");
    check_text("the second output", second, "out-22");
    number_text(-1, s);
    check_text("an empty output", s, "");
    two_texts(a, b);
    check_text("the first of two outputs", a, "left");
    check_text("the second of two outputs", b, "right");
    allocated_text(s);
    check_text("an output the foreign side allocated", s, "allocated");
    s = "other";
    check("the allocated text is intact", allocated_text_is_intact(), 1);

    s = "keep";
    check("the text an inout arrived with", keep(s), 1);
    check_text("an inout left alone", s, "keep");
    s = "one";
    bracket(s);
    first = s;
    s = "";
    bracket(s);
    check_text("the first inout replaced", first, "<one>");
    check_text("the second inout replaced", s, "<>");

    #1;
    changes = 0;
    watched = "w";
    #1;
    check("changes after an assignment", changes, 1);
    bracket(watched);
    #1;
    check_text("the watched inout", watched, "<w>");
    check("changes after an inout replaced", changes, 2);

    first = numbered(3);
    second = numbered(4);
    check_text("the first result", first, "res-3");
    check_text("the second result", second, "res-4");
    check_text("two results of one expression",
               {numbered(5), numbered(6)}, "res-5res-6");

    s = "io";
    exchange("in", a, s);
    check_text("a task's output", a, "from in");
    check_text("a task's inout", s, "io done");
    $display("All checks passed");
  end
endmodule

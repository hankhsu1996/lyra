// A string crosses to an exported subroutine by the rules an import's does (LRM
// 35.7, Annex H.8.10): the foreign caller passes a pointer to its characters,
// and an output or inout one comes back as a pointer to the design's. The
// caller's characters are never written, whatever the subroutine does to the
// formal, and a value the design kept from an input is its own copy. The same
// holds of a string that is a member of a structure or an element of an array,
// each of which crosses as a string of its own (Annex H.8.10.1).
module Top;
  typedef struct {
    int n;
    string s;
  } record_t;

  import "DPI-C" context function int drive_functions();
  import "DPI-C" context task drive_task(output int failed);

  export "DPI-C" function take_input;
  export "DPI-C" function give_outputs;
  export "DPI-C" function change_inout;
  export "DPI-C" function length_of_inout;
  export "DPI-C" function numbered;
  export "DPI-C" function change_record;
  export "DPI-C" function change_array;
  export "DPI-C" task exchange;

  string kept;
  int inputs_seen;

  function void take_input(input string s);
    kept = s;
    s.putc(0, "#");
    s = {s, " and more"};
  endfunction

  function void give_outputs(output string a, output string b, output string c);
    a = "alpha";
    b = "beta";
    c = "";
  endfunction

  function void change_inout(inout string s);
    s = {s, "-changed"};
  endfunction

  function int length_of_inout(inout string s);
    return s.len();
  endfunction

  function string numbered(input int n);
    return $sformatf("value %0d", n);
  endfunction

  function void change_record(
      input record_t i, output record_t o, inout record_t io);
    if (i.s == "rec in" && io.s == "rec io") inputs_seen++;
    i.s = "scribble";
    i.n = -1;
    o.n = 5;
    o.s = "rec out";
    io.s = {io.s, "!"};
  endfunction

  function void change_array(
      input string i[1:0], output string o[1:0], inout string io[1:0]);
    if (i[0] == "i0" && i[1] == "i1" && io[1] == "io1") inputs_seen++;
    i[0] = "scribble";
    o[0] = "o0";
    o[1] = "o1";
    io[1] = "new1";
  endfunction

  task exchange(input string i, output string o, inout string io);
    o = {i, "+"};
    #1;
    io = {io, "*"};
  endtask

  int functions_failed = -1;
  int task_failed = -1;

  initial begin
    functions_failed = drive_functions();
    drive_task(task_failed);
  end

  final begin
    if (functions_failed !== 0)
      $fatal(1, "the foreign side's check %0d failed", functions_failed);
    if (task_failed !== 0)
      $fatal(1, "the foreign side's check %0d failed", task_failed);
    if (kept != "input text")
      $fatal(1, "the kept input was '%s', expected 'input text'", kept);
    if (inputs_seen !== 2)
      $fatal(1, "%0d calls saw their aggregates, expected 2", inputs_seen);
    $display("All checks passed");
  end
endmodule

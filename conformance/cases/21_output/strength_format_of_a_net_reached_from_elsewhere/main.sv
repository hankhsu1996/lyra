// The strength conversion writes the strength of the net its operand names (LRM
// 21.2.1.4), however the name reaches the net: a hierarchical name, a virtual
// interface (LRM 25.9), a name a modport gives (LRM 25.5.4), or an element of
// an array of nets. It writes the strength the net has when the operand is
// evaluated, which for a deferred assertion's action is where the assertion is
// reached (LRM 16.4).
interface Lines;
  wire line;
  wire [1:0] pair;
  modport Reader(input line, inout .low(pair[0]));
endinterface

module Reading(Lines.Reader lines, output string text);
  initial begin
    #1;
    text = $sformatf("%v %v", lines.line, lines.low);
  end
endmodule

module Child;
  wire inner;
  assign (weak0, weak1) inner = 1'b1;
endmodule

module Top;
  Lines lines();
  assign (weak0, weak1) lines.line = 1'b0;
  assign (pull0, pull1) lines.pair = 2'b01;
  virtual Lines handle = lines;

  Child child();

  wire rows[2];
  assign (pull0, pull1) rows[0] = 1'b1;
  assign (weak0, weak1) rows[1] = 1'b0;

  wire asserted;
  assign (pull0, pull1) asserted = 1'b0;

  string through_modport;
  string through_handle = "unset";
  string through_hierarchy = "unset";
  string of_an_element = "unset";
  string at_the_assertion = "unset";
  string computed = "unset";
  string format = "%v";
  int row = 0;

  Reading reading(.lines(lines), .text(through_modport));

  function void keep(string text);
    at_the_assertion = text;
  endfunction

  function automatic int next_row();
    row++;
    return row;
  endfunction

  initial begin
    #1;
    through_handle = $sformatf("%v %v", handle.line, handle.pair[0]);
    through_hierarchy = $sformatf("%v", child.inner);
    of_an_element = $sformatf("%v %v", rows[0], rows[next_row()]);
    computed = $sformatf(format, handle.pair[0]);
    assert #0 (row == 0) else keep($sformatf("%v", asserted));
  end

  final begin
    if (through_modport != "We0 Pu1")
      $fatal(1, "through_modport was '%s'", through_modport);
    if (through_handle != "We0 Pu1")
      $fatal(1, "through_handle was '%s'", through_handle);
    if (through_hierarchy != "We1")
      $fatal(1, "through_hierarchy was '%s'", through_hierarchy);
    if (of_an_element != "Pu1 We0")
      $fatal(1, "of_an_element was '%s'", of_an_element);
    if (at_the_assertion != "Pu0")
      $fatal(1, "at_the_assertion was '%s'", at_the_assertion);
    if (computed != "Pu1") $fatal(1, "computed was '%s'", computed);
    if (row !== 1) $fatal(1, "row was %0d, expected 1", row);
    $display("All checks passed");
  end
endmodule

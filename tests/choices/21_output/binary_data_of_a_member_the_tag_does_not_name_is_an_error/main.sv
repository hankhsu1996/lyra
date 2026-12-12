// @reports: error
//
// %u writes an unpacked union as its first member, and a structure as each of
// its members in turn, "as though the operation were performed on each member"
// (LRM 21.2.1.1). Reading a member of a tagged union whose tag names another is
// a run-time error (LRM 11.9), so Lyra takes that reading to be the one %u
// makes of a tagged union's first member, here inside a structure, and ends
// the run there with the error the read raises.
module Top;
  typedef union tagged {
    bit [31:0] first;
    bit [63:0] second;
  } choice;

  typedef struct {
    bit [31:0] lead;
    choice held;
  } holder;

  holder h;
  string text;

  initial begin
    h.lead = 32'h11;
    h.held = tagged second 64'h1;
    $display("Ready for the report");
    text = $sformatf("%u", h);
    $display("All checks passed");
  end
endmodule

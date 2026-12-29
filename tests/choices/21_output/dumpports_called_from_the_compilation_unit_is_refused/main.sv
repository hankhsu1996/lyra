// @rejected:
//
// A $dumpports naming no module dumps "the module from which $dumpports is
// called" (LRM 21.7.3.1). A subroutine of the compilation-unit scope is in no
// module, whichever module calls it, so the standard names nothing to dump and
// Lyra refuses the call. Naming a file names no module.
string file = "unit.evcd";

function void dump();
  $dumpports(file);
endfunction

module Top (input logic a);
  initial begin
    dump();
    #1 $display("the program the standard leaves unsettled ran");
  end
endmodule

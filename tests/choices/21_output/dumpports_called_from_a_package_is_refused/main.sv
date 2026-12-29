// @rejected:
//
// A $dumpports naming no module dumps "the module from which $dumpports is
// called" (LRM 21.7.3.1). A package is in no module, and neither is a class it
// declares, so the standard names nothing to dump and Lyra refuses the call.
package Dumping;
  class Dumper;
    function void Dump();
      $dumpports(, "package_class.evcd");
    endfunction
  endclass
endpackage

module Top (input logic a);
  initial begin
    static Dumping::Dumper dumper = new;
    dumper.Dump();
    #1 $display("the program the standard leaves unsettled ran");
  end
endmodule

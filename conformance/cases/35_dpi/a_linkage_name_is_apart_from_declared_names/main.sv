// The names imported and exported subroutines are linked by are a name space of
// their own (LRM 35.4), so one of them may be the name of a function, a class
// or a module of the design, and two imports may each be linked by the other's
// name. A linkage name follows the C convention, digits and underscores past
// its first letter and case kept, and the name a declaration gives explicitly or by
// default may be written as an escaped identifier, whose backslash and closing
// space are no part of it, even where it is a keyword of SystemVerilog. One
// foreign subroutine may be imported in any number of scopes, and under
// several names, each import with argument names and defaults of its own, and
// all of them reach the one C function. An exported function is reached by the
// name its export gives it, and the design calls the same function by the name
// it declares (LRM 35.7).
import "DPI-C" scale = function int unit_scale(int uv, int uf = 2);

function automatic int shared_name(int x);
  return x + 1000;
endfunction

class Widget;
  int v = 5;
endclass

module Other;
endmodule

package Pkg;
  import "DPI-C" function int scale(int pv, int pf = 3);
endpackage

interface Ifc;
  import "DPI-C" function int scale(int iv, int \if = 4);
endinterface

module Sub;
  import "DPI-C" function int scale(int sv = 6, int sf = 5);
endmodule

module Top;
  import "DPI-C" shared_name = function int foreign_shared(int x);
  import "DPI-C" Widget = function int foreign_widget(int x);
  import "DPI-C" Other = function int foreign_other(int x);
  import "DPI-C" function int under__1_(int x);
  import "DPI-C" function int CaseName(int x);
  import "DPI-C" function int casename(int x);
  import "DPI-C" swap_a = function int swap_b(int x);
  import "DPI-C" swap_b = function int swap_a(int x);
  import "DPI-C" \begin = function int \init[2] (int x);
  import "DPI-C" function int \module (int x);
  import "DPI-C" function int \plain_name (int x);

  import "DPI-C" function int scale(int value, int factor = 8);
  import "DPI-C" scale = function int scale_more(int value, int factor = 9);
  import "DPI-C" next_ticket = function int ticket_one();
  import "DPI-C" next_ticket = function int ticket_two();

  import "DPI-C" context function int call_the_exports(int x);
  export "DPI-C" plus_forty = function \f+ ;
  export "DPI-C" \always = function plus_fifty;
  export "DPI-C" function tally;

  function int \f+ (int x);
    return x + 40;
  endfunction

  function int plus_fifty(int x);
    return x + 50;
  endfunction

  function int tally();
    static int calls = 0;
    calls++;
    return calls;
  endfunction

  Other other ();
  Ifc ifc ();
  Sub sub ();

  for (genvar i = 0; i < 2; i++) begin : g
    import "DPI-C" function int scale(int gv, int gf = 10 + i);
    int seen;
    initial seen = scale(5);
  end

  function automatic void check(string what, int got, int want);
    if (got !== want) $fatal(1, "%s was %0d, expected %0d", what, got, want);
  endfunction

  initial begin
    automatic Widget w = new;
    check("a function's name, foreign", foreign_shared(1), 2);
    check("a function's name, native", shared_name(1), 1001);
    check("a class's name", foreign_widget(1), 3);
    check("the class of that name", w.v, 5);
    check("a module's name", foreign_other(1), 4);
    check("underscores and a digit", under__1_(1), 11);
    check("upper case", CaseName(1), 21);
    check("lower case", casename(1), 31);
    check("the import linked as swap_a", swap_b(1), 101);
    check("the import linked as swap_b", swap_a(1), 201);
    check("a keyword given explicitly", \init[2] (1), 12);
    check("a keyword by default", \module (1), 22);
    check("an ordinary name escaped", plain_name(1), 401);

    check("the compilation unit's import", unit_scale(5), 10);
    check("a package's import", Pkg::scale(5), 15);
    check("an interface's import", ifc.scale(5), 20);
    check("a module's import", sub.scale(5), 25);
    check("a module's import by defaults alone", sub.scale(), 30);
    check("this module's import", scale(5), 40);
    check("its second import of one name", scale_more(5), 45);
    check("the unit's argument names", unit_scale(.uf(6), .uv(7)), 42);
    check("the package's argument names", Pkg::scale(.pf(6), .pv(8)), 48);
    check("the interface's argument names", ifc.scale(.\if (6), .iv(9)), 54);
    check("a generate block's import", g[0].scale(5), 50);
    check("the next generate block's import", g[1].scale(5), 55);
    check("the state of one C function", ticket_one(), 1);
    check("that state by the other name", ticket_two(), 2);

    check("the exports called from C", call_the_exports(1), 41 * 1000 + 51);
    check("an exported function's third call", tally(), 3);
    check("an exported function by its own name", plus_fifty(4), 54);
    #1;
    check("a call inside a generate block", g[0].seen, 50);
    check("a call inside the next", g[1].seen, 55);
    $display("All checks passed");
  end
endmodule

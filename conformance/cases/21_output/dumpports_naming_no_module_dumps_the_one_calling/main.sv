// A $dumpports naming no module dumps the ports of the module it is called
// from (LRM 21.7.3.1), which is the instance whose code the call is, wherever
// in that code it stands: a procedure, a process a method forks, or a method,
// static or not, of a class the module, a block of it or another class
// declares, whoever calls the method. Each instance is dumped by one call,
// since the clause has each scope dumped be unique. The dumps the run writes
// are held to the ones in expected/, read as the standard reads a dump.
`timescale 1ns / 1ns
package Shared;
  virtual class Dumper;
    pure virtual function void Dump();
  endclass

  Dumper handed;
endpackage

module Leaf #(string From = "") (input logic a);
  class Plain;
    extern function void Dump();
  endclass

  function void Plain::Dump();
    $dumpports(, "method.evcd");
  endfunction

  class Sized #(int N = 1);
    static function void Dump();
      $dumpports(, "static_method.evcd");
    endfunction

    class Inner;
      function void Dump();
        $dumpports(, "nested_class.evcd");
      endfunction
    endclass
  endclass

  class Forking;
    task Dump();
      fork
        $dumpports(, "forked.evcd");
      join
    endtask
  endclass

  class Handed extends Shared::Dumper;
    virtual function void Dump();
      $dumpports(, "called_elsewhere.evcd");
    endfunction
  endclass

  if (From == "procedure") begin
    initial $dumpports(, "procedure.evcd");
  end else if (From == "block") begin : g
    class InBlock;
      function void Dump();
        $dumpports(, "block_class.evcd");
      endfunction
    endclass

    initial begin
      static InBlock dumper = new;
      dumper.Dump();
    end
  end else if (From == "method") begin
    initial begin
      static Plain dumper = new;
      dumper.Dump();
    end
  end else if (From == "static_method") begin
    initial Sized #(2)::Dump();
  end else if (From == "nested_class") begin
    initial begin
      static Sized #(3)::Inner dumper = new;
      dumper.Dump();
    end
  end else if (From == "forked") begin
    initial begin
      static Forking dumper = new;
      dumper.Dump();
    end
  end else if (From == "called_elsewhere") begin
    initial begin
      static Handed dumper = new;
      Shared::handed = dumper;
    end
  end
endmodule

module Top;
  logic clk = 0;

  Leaf #("procedure") procedure (.a(clk));
  Leaf #("block") block (.a(clk));
  Leaf #("method") method (.a(clk));
  Leaf #("static_method") static_method (.a(clk));
  Leaf #("nested_class") nested_class (.a(clk));
  Leaf #("forked") forked (.a(clk));
  Leaf #("called_elsewhere") called_elsewhere (.a(clk));

  initial begin
    wait (Shared::handed != null);
    Shared::handed.Dump();
  end

  initial begin
    #1 clk = 1;
    #1 clk = 0;
    #1 $display("All checks passed");
  end
endmodule

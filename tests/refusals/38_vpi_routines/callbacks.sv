// What a design's foreign half asks to be called back on (LRM 38.36): a
// variable, and a disable of a block, of a task of a module and of a package,
// and of one imported from C.
package P;
  task automatic waits();
    #1;
  endtask
endpackage

module Top;
  import "DPI-C" context function void ask();

  import "DPI-C" context task outside();

  int count;

  task waits();
    #1;
  endtask

  initial begin : block
    ask();
  end
endmodule

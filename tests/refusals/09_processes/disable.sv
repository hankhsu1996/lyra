package Shared;
  task waits;
    #1;
  endtask
endpackage

task unit_waits;
  #1;
endtask

module Child;
  initial begin : waiting
    #5;
  end
endmodule

module Top;
  class Node;
    static task waits;
      #1;
    endtask
  endclass

  Child child ();

  initial #1 disable child.waiting;
  initial disable Shared::waits;  // refused: naming 'waits', which a package, a class or a compilation unit declares, as a scope is not yet supported
  initial disable unit_waits;  // refused: naming 'unit_waits', which a package, a class or a compilation unit declares, as a scope is not yet supported
  initial disable Node::waits;  // refused: naming 'waits', which a package, a class or a compilation unit declares, as a scope is not yet supported
endmodule

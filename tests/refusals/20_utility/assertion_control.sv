package Shared;
  task checks;
    assert (0);
  endtask
endpackage

task unit_checks;
  assert (0);
endtask

checker Watcher;
endchecker

module Top;
  import "DPI-C" function void foreign();

  class Node;
    extern task checks;
  endclass
  task Node::checks;
    assert (0);
  endtask

  task checks;
    assert (0);
  endtask

  initial $assertoff(0, Top);
  initial $assertoff(0, checks);
  initial $assertoff(0, foreign);
  initial $assertoff(0, Node);  // refused: a class named by an assertion control task is not yet supported
  initial $assertoff(0, Watcher);  // refused: a checker named by an assertion control task is not yet supported
  initial $assertoff(0, Shared::checks);  // refused: naming 'checks', which a package, a class or a compilation unit declares, as a scope is not yet supported
  initial $assertoff(0, unit_checks);  // refused: naming 'unit_checks', which a package, a class or a compilation unit declares, as a scope is not yet supported
  initial $assertoff(0, Node::checks);  // refused: naming 'checks', which a package, a class or a compilation unit declares, as a scope is not yet supported
endmodule

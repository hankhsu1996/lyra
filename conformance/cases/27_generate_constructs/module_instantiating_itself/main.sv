// A module instantiates itself under a conditional generate, each instance
// handing the next a smaller parameter until one builds the other alternative
// (LRM 27.2, 27.5). Every depth but the last builds the same structure from
// the same text, and each instance still holds its own values and runs its own
// continuous assignments, read here by hierarchical names from the top. Each
// instance also names its child's parameter, which the child declares at the
// same place in the same text and holds at a value of its own.
module Count #(parameter int DEPTH = 0);
  int depth = DEPTH;
  int leaves;
  int child_depth;
  if (DEPTH > 0) begin : deeper
    Count #(.DEPTH(DEPTH - 1)) left (), right ();
    assign leaves = left.leaves + right.leaves;
    assign child_depth = left.DEPTH;
  end else begin : leaf
    assign leaves = 1;
    assign child_depth = -1;
  end
endmodule

module Top;
  Count #(.DEPTH(3)) tree ();

  final begin
    if (tree.leaves !== 8)
      $fatal(1, "tree.leaves was %0d, expected 8", tree.leaves);
    if (tree.depth !== 3)
      $fatal(1, "tree.depth was %0d, expected 3", tree.depth);
    if (tree.deeper.left.depth !== 2)
      $fatal(1, "tree.deeper.left.depth was %0d, expected 2",
             tree.deeper.left.depth);
    if (tree.deeper.right.deeper.left.leaves !== 2)
      $fatal(1, "tree.deeper.right.deeper.left.leaves was %0d, expected 2",
             tree.deeper.right.deeper.left.leaves);
    if (tree.child_depth !== 2)
      $fatal(1, "tree.child_depth was %0d, expected 2", tree.child_depth);
    if (tree.deeper.right.child_depth !== 1)
      $fatal(1, "tree.deeper.right.child_depth was %0d, expected 1",
             tree.deeper.right.child_depth);
    if (tree.deeper.left.deeper.right.deeper.left.depth !== 0)
      $fatal(1, "the deepest instance's depth was %0d, expected 0",
             tree.deeper.left.deeper.right.deeper.left.depth);
    $display("All checks passed");
  end
endmodule

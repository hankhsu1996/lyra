package Constants;
  parameter int kWhole = 3;
  parameter int kList[] = '{1, 2, 3};
  parameter chandle kNone = null;
endpackage

module Top;
  class Node;
  endclass
  typedef struct {
    int q[$];
    int n;
  } holds_queue_t;
  typedef union tagged {
    int number;
    void nothing;
  } tagged_t;

  localparam int kFixed[3] = '{1, 2, 3};
  localparam holds_queue_t kQueued = '{'{1, 2}, 3};
  localparam chandle kNoHandle = null;
  localparam Node kNoObject = null;
  localparam tagged_t kTagged = tagged number 3;

  initial $display(kFixed[1], Constants::kWhole);
  initial $display(kQueued.n);  // refused: a constant holding a dynamic array, a queue or an associative array is not yet supported
  initial $display(kNoHandle == null);  // refused: a constant of type 'chandle' is not yet supported
  initial $display(kNoObject == null);  // refused: a constant of type 'Node' is not yet supported
  initial $display(kTagged.number);  // refused: a constant of type 'Top.tagged_t' is not yet supported
  initial $display(Constants::kList[1]);  // refused: a constant holding a dynamic array, a queue or an associative array is not yet supported
  initial $display(Constants::kNone == null);  // refused: a constant of type 'chandle' is not yet supported
endmodule

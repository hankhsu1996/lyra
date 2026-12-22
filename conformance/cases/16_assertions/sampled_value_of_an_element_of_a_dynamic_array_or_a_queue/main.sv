// The sampled value of an element is its value when the time slot began (LRM
// 16.5.1), wherever the array holding it keeps its elements: a dynamic array
// or a queue keeps them apart from the variable naming it, inside a structure,
// behind a virtual interface, or in a property a class method reads.
//
// One procedure writes an element of each at every positive edge, and moves
// the queue's elements by pushing or popping at its front. It reads each
// sampled value before its writes and again after them, so both reads see the
// slot's own writes or none, and it compares them with copies it made at the
// end of the slot before. Nothing else writes the arrays, so every check holds
// whatever order the procedures of a slot run in.
interface Holder;
  typedef struct {int values[];} Values;
  int elements[];
  int queued[$];
  Values held;
endinterface

class Counts;
  int elements[];
  int began = 0;
  int wrong = 0;

  function automatic void check_began();
    if ($sampled(elements[3]) != began) wrong = wrong + 1;
  endfunction
endclass

module Top;
  typedef struct {int values[];} Values;

  logic clk = 0;
  int edges = 0;
  int wrong = 0;

  Values held;
  int queued[$];
  Holder holder ();
  virtual Holder through;
  Counts counts;

  int held_began = 0;
  int queued_began = 0;
  int through_elements_began = 0;
  int through_queued_began = 0;
  int through_held_began = 0;

  always #5 clk = ~clk;

  function automatic void check_began();
    if ($sampled(held.values[3]) != held_began) wrong = wrong + 1;
    if ($sampled(queued[1]) != queued_began) wrong = wrong + 1;
    if ($sampled(through.elements[3]) != through_elements_began) wrong = wrong + 1;
    if ($sampled(through.queued[1]) != through_queued_began) wrong = wrong + 1;
    if ($sampled(through.held.values[2]) != through_held_began) wrong = wrong + 1;
    counts.check_began();
  endfunction

  initial begin
    held.values = new[8];
    queued = '{0, 0, 0, 0};
    through = holder;
    through.elements = new[8];
    through.queued = '{0, 0, 0, 0};
    through.held.values = new[8];
    counts = new;
    counts.elements = new[8];
  end

  always @(posedge clk) begin
    edges = edges + 1;
    check_began();
    held.values[3] = edges;
    queued[1] = edges;
    if (edges % 2 == 0) queued.push_front(edges + 100);
    else void'(queued.pop_front());
    through.elements[3] = edges;
    through.queued[1] = edges;
    through.held.values[2] = edges;
    counts.elements[3] = edges;
    check_began();
    held_began = held.values[3];
    queued_began = queued[1];
    through_elements_began = through.elements[3];
    through_queued_began = through.queued[1];
    through_held_began = through.held.values[2];
    counts.began = counts.elements[3];
  end

  initial begin
    #100;
    $finish;
  end

  final begin
    if (edges < 9) $fatal(1, "the clock reached %0d positive edges, expected 9", edges);
    if (wrong != 0) $fatal(1, "%0d sampled values were not what their slot began with", wrong);
    if (counts.wrong != 0)
      $fatal(1, "%0d sampled values of a property were not what their slot began with",
             counts.wrong);
    $display("All checks passed");
  end
endmodule

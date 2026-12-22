// The sampled value of a queue, a dynamic array or an associative array is
// its value when the time slot began (LRM 16.5.1), elements and size alike,
// whether a write in the slot grew it and then wrote one of its elements or
// wrote an element and left its size alone.
//
// At odd positive edges one procedure pushes onto the queue and writes its
// first element, resizes the dynamic array and writes its first element, and
// adds an entry to the associative array and rewrites another; at every
// fourth edge it writes only the last element of the queue and of the dynamic
// array; at the edges between it leaves all three alone. It reads each sampled
// value before its writes and again after them, and compares them with copies
// it made at the end of the slot before. Nothing else writes the variables, so
// every check holds whatever order the procedures of a slot run in.
module Top;
  logic clk = 0;
  int edges = 0;
  int wrong = 0;

  int queue[$];
  int dynamic[];
  int associative[int];

  int queue_began[$];
  int dynamic_began[];
  int associative_began[int];

  always #5 clk = ~clk;

  // The positions are automatic, so a sampled value reads them as they are
  // now (LRM 16.5.1), and selects the element a slot writing only one writes.
  function automatic void check_began();
    int queue_last = queue_began.size() - 1;
    int dynamic_last = dynamic_began.size() - 1;
    if ($sampled(queue) != queue_began) wrong = wrong + 1;
    if ($sampled(queue.size()) != queue_began.size()) wrong = wrong + 1;
    if ($sampled(dynamic) != dynamic_began) wrong = wrong + 1;
    if ($sampled(associative) != associative_began) wrong = wrong + 1;
    if ($sampled(associative.num()) != associative_began.num()) wrong = wrong + 1;
    if (queue_last >= 0 && $sampled(queue[queue_last]) != queue_began[queue_last])
      wrong = wrong + 1;
    if (dynamic_last >= 0 && $sampled(dynamic[dynamic_last]) != dynamic_began[dynamic_last])
      wrong = wrong + 1;
  endfunction

  always @(posedge clk) begin
    edges = edges + 1;
    check_began();
    if (edges % 2 == 1) begin
      queue.push_back(edges);
      queue[0] = queue[0] + 100;
      dynamic = new[dynamic.size() + 1] (dynamic);
      dynamic[0] = edges;
      associative[edges] = edges;
      associative[1] = -edges;
    end else if (edges % 4 == 0) begin
      queue[queue.size()-1] = -edges;
      dynamic[dynamic.size()-1] = -edges;
    end
    check_began();
    queue_began = queue;
    dynamic_began = dynamic;
    associative_began = associative;
  end

  initial begin
    #100;
    $finish;
  end

  final begin
    if (edges < 9) $fatal(1, "the clock reached %0d positive edges, expected 9", edges);
    if (wrong != 0) $fatal(1, "%0d sampled values were not what their slot began with", wrong);
    $display("All checks passed");
  end
endmodule

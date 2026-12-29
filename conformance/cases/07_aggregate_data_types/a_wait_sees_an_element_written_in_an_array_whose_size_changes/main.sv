// An element of a dynamic array or a queue is written by its index (LRM 7.5,
// 7.10.1). A write giving another value is an event for a wait reading it, one
// giving the value it holds is none (LRM 4.3, 9.4.2), and an index naming no
// element writes nothing (LRM 7.4.5), except the one past a queue's last
// element, which appends (LRM 7.10.1). A wait reads one element, or how many
// there are, and an element is written whole, by a member and by bits of it.
module Watched #(type T = int, T First = T'(1), T Second = T'(2))();
  T dynamic[];
  T queue[$];
  int dynamic_woken, first_woken, second_woken, size_woken;
  always @(dynamic[1]) dynamic_woken++;
  always @(queue[0]) first_woken++;
  always @(queue[1]) second_woken++;
  always @(queue.size()) size_woken++;

  function automatic void start_counting();
    dynamic_woken = 0;
    first_woken = 0;
    second_woken = 0;
    size_woken = 0;
  endfunction

  task automatic expect_woken(string what, int of_dynamic, int of_first,
                              int of_second, int of_size);
    #1;
    if (dynamic_woken !== of_dynamic || first_woken !== of_first
        || second_woken !== of_second || size_woken !== of_size)
      $fatal(1, "%m: %s woke %0d %0d %0d %0d, expected %0d %0d %0d %0d", what,
             dynamic_woken, first_woken, second_woken, size_woken,
             of_dynamic, of_first, of_second, of_size);
    start_counting();
  endtask

  integer unknown = 'x;

  initial begin
    #1;
    dynamic = '{First, First, First};
    queue = '{First, First, First};
    #1;
    start_counting();

    dynamic[1] = First;
    queue[1] = First;
    expect_woken("an equal element", 0, 0, 0, 0);
    dynamic[1] = Second;
    queue[1] = Second;
    expect_woken("another element", 1, 0, 1, 0);
    dynamic[0] = Second;
    queue[0] = Second;
    expect_woken("the element beside", 0, 1, 0, 0);

    dynamic[3] = Second;
    dynamic[-1] = Second;
    dynamic[unknown] = Second;
    queue[5] = Second;
    queue[-1] = Second;
    queue[unknown] = Second;
    expect_woken("an index naming no element", 0, 0, 0, 0);
    if (dynamic.size() !== 3 || queue.size() !== 3)
      $fatal(1, "%m: an index naming no element changed a size");

    queue[$+1] = First;
    expect_woken("an append", 0, 0, 0, 1);
    if (queue.size() !== 4 || queue[3] !== First || queue[1] !== Second
        || queue[0] !== Second || dynamic[1] !== Second)
      $fatal(1, "%m: the arrays hold %p and %p", dynamic, queue);

    dynamic[1] = first_after_growing();
    expect_woken("a value whose function grows the array", 1, 0, 0, 0);
    if (dynamic.size() !== 500 || dynamic[1] !== First
        || dynamic[0] !== Second || dynamic[2] !== First)
      $fatal(1, "%m: a grown array holds %0d elements, the written one %p",
             dynamic.size(), dynamic[1]);
  end

  // The elements stay what they are (LRM 7.5.1), so what the write names is an
  // element whichever of the two is evaluated first.
  function automatic T first_after_growing();
    dynamic = new[500](dynamic);
    return First;
  endfunction
endmodule

module Top;
  typedef struct packed {
    logic [7:0] high;
    logic [7:0] low;
  } packed_t;

  Watched #(logic [7:0]) narrow();
  Watched #(logic [99:0]) past_a_word();
  Watched #(string, "one", "two") text();

  packed_t queue[$] = '{16'h0102, 16'h0304};
  logic [199:0] vectors[] = '{200'd1, 200'd2};
  int members, bits;
  always @(queue[1].low) members++;
  always @(vectors[1][64+:64]) bits++;

  initial begin
    #1;
    members = 0;
    bits = 0;
    queue[1].low = 8'h04;
    vectors[1][64+:8] = 8'h00;
    #1;
    if (members !== 0 || bits !== 0) $fatal(1, "an equal part was an event");
    queue[1].high = 8'h09;
    vectors[1][0+:8] = 8'h77;
    #1;
    if (members !== 0 || bits !== 0) $fatal(1, "a part beside was an event");
    queue[1].low = 8'h05;
    vectors[1][120+:16] = 16'hffff;
    #1;
    if (members !== 1 || bits !== 1)
      $fatal(1, "changed parts woke %0d and %0d, expected 1 and 1",
             members, bits);
    queue[7].low = 8'hff;
    vectors[2][0+:8] = 8'hff;
    if (queue.size() !== 2 || queue[1] !== 16'h0905 || vectors[0] !== 200'd1
        || vectors[1] !== {64'd0, 16'hffff, 112'd0, 8'h77})
      $fatal(1, "the arrays hold %p and %p", queue, vectors);
    // Past the last check of every instance above.
    #100 $display("All checks passed");
  end
endmodule

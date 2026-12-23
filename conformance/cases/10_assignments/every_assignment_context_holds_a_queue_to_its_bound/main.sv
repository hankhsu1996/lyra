// A bounded queue holds no element past its bound after any write (LRM 7.10.5),
// and what gives it a value as an assignment does is a write like any other: an
// argument passed in, out or both ways (LRM 13.5), a function's
// result (LRM 13.4.1), a cast and a bit-stream cast (LRM 6.24), an item of an
// assignment pattern of a structure or an array (LRM 10.9), a conditional
// operator's result, a loop's initialization and step (LRM 12.7.1), a tagged
// union expression (LRM 11.9), a variable port (LRM 23.3.3.2), a continuous
// assignment (LRM 10.3.2), a nonblocking assignment (LRM 10.4.2). Each takes the
// elements the target's bound admits and leaves the target its bound, so the
// target is grown afterwards wherever it can be.
module Follower(input var int queue [$:1], output var int grown [$:2]);
  assign grown = {queue, 7, 8};
endmodule

module Top;
  typedef int narrow_q [$:1];
  typedef int free_q [$];
  typedef byte bytes_q [$:1];

  typedef struct {
    int id;
    narrow_q held;
  } holder_t;

  typedef union tagged {
    void none;
    narrow_q held;
  } choice_t;

  function automatic void holds_two(string what, free_q value, int first, int second);
    if (value.size() !== 2 || value[0] !== first || value[1] !== second)
      $fatal(1, "%s held %p, expected %0d and %0d", what, value, first, second);
  endfunction

  function automatic void passed_in(input narrow_q value);
    holds_two("an input argument", value, 1, 2);
    value.push_back(9);
    holds_two("an input argument grown", value, 1, 2);
    value = '{};
    value.push_back(5);
    value.push_back(6);
    value.push_back(7);
    holds_two("an input argument filled again", value, 5, 6);
  endfunction

  function automatic void passed_out(output narrow_q value);
    value.push_back(3);
    value.push_back(4);
    value.push_back(5);
  endfunction

  function automatic void passed_out_free(output free_q value);
    value = '{3, 4, 5, 6};
  endfunction

  function automatic void passed_both(inout narrow_q value);
    holds_two("an inout argument", value, 1, 2);
    value = '{2};
    value.push_back(3);
    value.push_back(4);
  endfunction

  function automatic narrow_q named_result(int count);
    for (int i = 1; i <= count; i++) named_result.push_back(i);
  endfunction

  function automatic narrow_q returned(free_q value);
    return value;
  endfunction

  function automatic free_q returned_free(narrow_q value);
    return value;
  endfunction

  free_q four = '{1, 2, 3, 4};
  narrow_q rows [3];
  holder_t pair [2];
  bytes_q bytes;
  int rounds;
  narrow_q narrow;
  free_q unlimited;
  holder_t holder;
  choice_t choice;
  narrow_q later;
  narrow_q driven;
  free_q driver;
  free_q source;
  narrow_q ported;
  int from_port [$:3];

  assign driven = driver;
  Follower follower(.queue(source), .grown(from_port));

  initial begin
    passed_in(four);
    passed_out(narrow);
    holds_two("an output argument", narrow, 3, 4);
    passed_out(unlimited);
    holds_two("an unbounded actual of a bounded output", unlimited, 3, 4);
    unlimited.push_back(5);
    if (unlimited.size() !== 3)
      $fatal(1, "an actual took the bound of its output argument: %p", unlimited);
    passed_out_free(narrow);
    holds_two("a bounded actual of an unbounded output", narrow, 3, 4);
    narrow.push_back(5);
    holds_two("that actual grown", narrow, 3, 4);
    unlimited = four;
    passed_both(unlimited);
    holds_two("an inout argument's actual", unlimited, 2, 3);
    unlimited.push_back(5);
    if (unlimited.size() !== 3)
      $fatal(1, "an actual took the bound of its inout argument: %p", unlimited);

    holds_two("a result assigned by its function's name", named_result(5), 1, 2);
    holds_two("a returned value", returned(four), 1, 2);
    unlimited = returned(four);
    unlimited.push_back(3);
    if (unlimited.size() !== 3)
      $fatal(1, "a variable took the bound of a result: %p", unlimited);
    narrow = returned_free(narrow_q'(four));
    narrow.push_back(3);
    holds_two("a variable given an unbounded result", narrow, 1, 2);
    holds_two("a cast", narrow_q'(four), 1, 2);

    holder = '{1, four};
    holder.held.push_back(9);
    holds_two("a pattern's member", holder.held, 1, 2);
    holder = '{held: four, id: 2};
    holder.held.push_back(9);
    holds_two("a pattern's named member", holder.held, 1, 2);

    // A pattern filling an array, by a default and by replication.
    rows = '{1: four, default: '{1}};
    foreach (rows[i]) begin
      rows[i].push_back(2);
      rows[i].push_back(9);
      holds_two("an array pattern's element", rows[i], 1, 2);
    end
    pair = '{2{'{1, four}}};
    foreach (pair[i]) begin
      pair[i].held.push_back(9);
      holds_two("a replicated structure's member", pair[i].held, 1, 2);
    end

    narrow = '{};
    narrow = four.size() == 4 ? four : narrow;
    narrow.push_back(9);
    holds_two("a conditional operator's result", narrow, 1, 2);
    for (narrow = four; rounds < 2; narrow = four) begin
      narrow.push_back(9);
      holds_two("a loop's initialization and step", narrow, 1, 2);
      narrow = '{};
      rounds++;
    end
    bytes = bytes_q'(32'h01020304);
    if (bytes.size() !== 2 || bytes[0] !== 1 || bytes[1] !== 2)
      $fatal(1, "a bit-stream cast gave %p, expected 1 and 2", bytes);

    choice = tagged held four;
    holds_two("a tagged union's member", choice.held, 1, 2);
    choice.held.push_back(9);
    holds_two("a tagged union's member grown", choice.held, 1, 2);

    later <= four;
    driver = four;
    source = four;
    #1;
    later.push_back(9);
    holds_two("a nonblocking assignment", later, 1, 2);
    holds_two("a continuous assignment", driven, 1, 2);
    if (from_port.size() !== 3 || from_port[1] !== 2 || from_port[2] !== 7)
      $fatal(1, "a port gave %p, expected 1, 2 and 7", from_port);
    $display("All checks passed");
  end
endmodule

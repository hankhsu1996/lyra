// "a nonvoid function call may be used as an implicit variable within an
// expression. This implicit variable shall be of the return type of the
// function" (LRM 13.4.1), and a built-in method may be called on it (LRM
// 13.4.3). So a method that changes the variable it is called on changes what
// the call returned, which no name holds: its answer is read from that value,
// and the variable the function copied from keeps what it had.
module Top;
  typedef int queue_t[$];
  queue_t held = '{3, 4, 5};
  int calls = 0;

  function automatic queue_t pending();
    calls++;
    return held;
  endfunction

  initial begin
    int first, last;
    first = pending().pop_front();
    if (first !== 3) $fatal(1, "the first was %0d, expected 3", first);
    last = pending().pop_back() + 1;
    if (last !== 6) $fatal(1, "the last and one was %0d, expected 6", last);
    if (held != queue_t'{3, 4, 5}) $fatal(1, "the queue copied from became %p", held);
    if (calls !== 2) $fatal(1, "%0d calls were made, expected 2", calls);
    $display("All checks passed");
  end
endmodule

// A mailbox stores its messages "in strict FIFO order" and suspends a put()
// where a bounded one is full (LRM 15.4.3). Where room for more than one comes
// free, a put() called before the suspended one has run finds room for its own
// message as well, and no clause says whose message is stored first. Lyra has
// it wait behind the one that came before it, so messages are stored in the
// order their put() calls were made. A get() called while another waits takes
// its turn the same way (LRM 15.4.5).
module Top;
  mailbox #(int) full = new(2);
  mailbox #(int) empty = new;
  int stored[$];
  int first_got, second_got;

  initial begin
    int message;
    full.put(1);
    full.put(2);
    fork
      full.put(3);
      begin
        #1;
        void'(full.try_get(message));
        void'(full.try_get(message));
        full.put(4);
      end
    join
    repeat (2) begin
      full.get(message);
      stored.push_back(message);
    end
    if (stored[0] !== 3 || stored[1] !== 4)
      $fatal(1, "the messages were stored as %p, expected 3 then 4", stored);

    fork
      empty.get(first_got);
      begin
        #1;
        empty.put(5);
        empty.put(6);
        empty.get(second_got);
      end
    join
    if (first_got !== 5 || second_got !== 6)
      $fatal(1, "the first get took %0d and the second %0d, expected 5 and 6",
             first_got, second_got);
    $display("All checks passed");
  end
endmodule

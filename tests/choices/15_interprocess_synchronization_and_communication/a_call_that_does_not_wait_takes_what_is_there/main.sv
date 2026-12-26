// A process waiting in get() "shall execute if enough keys have been returned"
// (LRM 15.3.2), and one waiting on a mailbox goes on once a message, or room
// for one, is there (LRM 15.4.3, 15.4.5). Between the call that returned what
// it waits for and the moment it runs, another call that does not wait may ask
// for the same keys, message or room, and the standard does not say whether
// they are still available to it. Lyra has them available until somebody takes
// them, so such a try_get() or try_put() succeeds and the waiter goes on
// waiting, first in line as it was. A get() lets no later caller go ahead of
// one that waits: LRM 15.3.3 has it return where enough keys are available, and
// also has the semaphore preserve the order of arrival, so one that finds a
// waiter waits behind it whatever is there. This case holds Lyra to that.
module Top;
  semaphore keys;
  mailbox #(int) inbox;
  mailbox #(int) full;
  int key_taken = -1;
  time two_got = 0;
  int got_order[$];
  int message_taken = -1, waited_for = -1, tried_for = -1;
  int room_taken = -1;
  int held[$];

  initial begin
    keys = new(0);
    fork
      begin
        keys.get(2);
        two_got = $time;
      end
      begin
        #1 keys.put(2);
        key_taken = keys.try_get(1);
        #1 keys.put(1);
      end
    join
  end

  semaphore line;
  initial begin
    line = new(0);
    fork
      begin
        line.get(2);
        got_order.push_back(1);
      end
      begin
        #1 line.get(1);
        got_order.push_back(2);
      end
      begin
        // One key is there, which this asks for and the second waiter too.
        #2 line.put(1);
        line.get(1);
        got_order.push_back(3);
      end
      #3 line.put(1);
      #4 line.put(1);
      #5 line.put(1);
    join
  end

  initial begin
    inbox = new;
    fork
      inbox.get(waited_for);
      begin
        #1 inbox.put(10);
        message_taken = inbox.try_get(tried_for);
        #1 inbox.put(20);
      end
    join
  end

  initial begin
    int taken;
    full = new(2);
    full.put(1);
    full.put(2);
    fork
      full.put(3);
      begin
        #1 full.get(taken);
        room_taken = full.try_put(4);
        #1 full.get(taken);
        #1;
        while (full.try_get(taken) > 0) held.push_back(taken);
      end
    join
  end

  final begin
    if (key_taken <= 0)
      $fatal(1, "try_get of a key a waiter was about to take answered %0d, expected a positive value",
             key_taken);
    if (two_got !== 2)
      $fatal(1, "the waiter for two got them at %0t, expected 2", two_got);
    if (got_order.size() !== 3 || got_order[0] !== 1 || got_order[1] !== 2 ||
        got_order[2] !== 3)
      $fatal(1, "the callers of get went on in the order %p, expected 1, 2, 3",
             got_order);
    if (message_taken <= 0)
      $fatal(1, "try_get of a message a waiter was about to take answered %0d, expected a positive value",
             message_taken);
    if (tried_for !== 10 || waited_for !== 20)
      $fatal(1, "try_get took %0d and the waiter %0d, expected 10 and 20",
             tried_for, waited_for);
    if (room_taken <= 0)
      $fatal(1, "try_put into room a waiter was about to take answered %0d, expected a positive value",
             room_taken);
    if (held.size() !== 2 || held[0] !== 4 || held[1] !== 3)
      $fatal(1, "the bounded mailbox held %p, expected 4 then 3", held);
    $display("All checks passed");
  end
endmodule

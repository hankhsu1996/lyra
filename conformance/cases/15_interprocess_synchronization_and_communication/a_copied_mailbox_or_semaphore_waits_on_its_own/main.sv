// A mailbox and a semaphore are classes (LRM 15.3, 15.4), so `new` followed by
// one makes a shallow copy of it (LRM 8.12): a mailbox holding the messages
// the copied one held, a semaphore holding as many keys. A process waits on
// the object it called, so a copy has none of the copied one's waiters, and a
// process waiting on the copy holds back nobody waiting on the copied one.
module Top;
  int checks_done;

  initial begin
    automatic mailbox #(int) a = new;
    automatic mailbox #(int) b;
    automatic int got;
    a.put(1);
    a.put(2);
    b = new a;
    if (b.num() != 2) $fatal(1, "the copied mailbox holds %0d messages", b.num());
    b.get(got);
    if (got != 1) $fatal(1, "the copied mailbox's first message was %0d", got);
    if (a.num() != 2) $fatal(1, "taking from the copy took from the copied mailbox");

    // A getter waiting on the empty copy does not hold up one on the source.
    void'(b.try_get(got));
    void'(a.try_get(got));
    void'(a.try_get(got));
    fork
      b.get(got);
    join_none
    #1;
    fork
      begin
        automatic int taken;
        a.get(taken);
        if (taken != 3) $fatal(1, "the source's getter took %0d", taken);
        checks_done++;
      end
    join_none
    #1;
    a.put(3);
    #1;
    disable fork;
  end

  initial begin
    automatic semaphore a = new(2);
    automatic semaphore b;
    b = new a;
    if (!b.try_get(2)) $fatal(1, "the copied semaphore did not hold 2 keys");
    if (!a.try_get(2)) $fatal(1, "taking the copy's keys took the source's");

    // A process waiting on the copy does not hold up one on the source.
    fork
      b.get(1);
    join_none
    #1;
    fork
      begin
        a.get(1);
        checks_done++;
      end
    join_none
    #1;
    a.put(1);
    #1;
    disable fork;
  end

  final begin
    if (checks_done !== 2) $fatal(1, "%0d of 2 waiters on a copied object were served", checks_done);
    $display("All checks passed");
  end
endmodule

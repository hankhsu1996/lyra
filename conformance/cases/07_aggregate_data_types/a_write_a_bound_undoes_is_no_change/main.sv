// @reports: warning count=19

// A bounded queue never has an element beyond its bound (LRM 7.10.5), so a write
// whose only new elements lie beyond it leaves the queue as it was. An update
// event is a change in the state of a variable (LRM 4.3), and a process whose
// sensitivity names the queue runs again where one happens (LRM 9.4.2.2), so
// such a write runs none, whether it names the queue itself, a structure or an
// array of any kind holding it, or a reference to it (LRM 13.5.2). A write that
// changes an element within the bound runs the process as any other write does.
module Top;
  typedef int bounded_q [$:1];
  typedef struct {
    int id;
    bounded_q held;
  } holder_t;

  bounded_q plain = '{1, 2};
  holder_t holder = '{7, '{1, 2}};
  bounded_q each [2] = '{'{1, 2}, '{3, 4}};
  int wide [$] = '{1, 2, 3};
  int other [$] = '{1, 9, 3};
  int plain_runs, holder_runs, each_runs;
  int plain_last, holder_last, each_last;

  bounded_q sized [] = '{'{1, 2}, '{3, 4}};
  bounded_q keyed [int] = '{5: '{1, 2}};
  int wide_each [2][$] = '{'{1, 2, 3}, '{3, 4, 5}};
  int wide_sized [][$] = '{'{1, 2, 3}, '{3, 4, 5}};
  int wide_keyed [int][$] = '{5: '{1, 2, 3}};
  bounded_q pair [2] = '{'{1, 2}, '{3, 4}};
  bounded_q pair_seen [2];
  bounded_q sized_seen [];
  bounded_q keyed_seen [int];
  int pair_runs, sized_runs, keyed_runs;

  always @* begin
    plain_last = plain[$];
    plain_runs++;
  end
  always @* begin
    holder_last = holder.held[$] + holder.id;
    holder_runs++;
  end
  always @* begin
    each_last = each[0][$] + each[1][$];
    each_runs++;
  end
  always @* begin
    pair_seen = pair;
    pair_runs++;
  end
  always @* begin
    sized_seen = sized;
    sized_runs++;
  end
  always @* begin
    keyed_seen = keyed;
    keyed_runs++;
  end

  task automatic store(ref bounded_q target, input int value [$]);
    target = value;
  endtask

  initial begin
    #1;
    plain_runs = 0;
    holder_runs = 0;
    each_runs = 0;
    pair_runs = 0;
    sized_runs = 0;
    keyed_runs = 0;

    plain = wide;
    #1;
    store(plain, wide);
    #1;
    plain <= wide;
    #1;
    plain.push_back(3);
    #1;
    if (plain_runs !== 0 || plain.size() !== 2)
      $fatal(1, "a write the bound undid ran its reader %0d times", plain_runs);
    plain = other;
    #1;
    if (plain_runs !== 1 || plain_last !== 9)
      $fatal(1, "a change ran its reader %0d times, read %0d", plain_runs, plain_last);
    store(plain, wide);
    #1;
    if (plain_runs !== 2 || plain_last !== 2)
      $fatal(1, "a change by reference ran its reader %0d times, read %0d", plain_runs, plain_last);

    holder = '{7, wide};
    #1;
    holder.held = wide;
    #1;
    if (holder_runs !== 0)
      $fatal(1, "a structure left as it was ran its reader %0d times", holder_runs);
    holder = '{8, wide};
    #1;
    if (holder_runs !== 1 || holder_last !== 10)
      $fatal(1, "a changed structure ran its reader %0d times, read %0d", holder_runs, holder_last);

    each = wide_each;
    #1;
    each[0] = wide;
    #1;
    if (each_runs !== 0)
      $fatal(1, "an array left as it was ran its reader %0d times", each_runs);
    each[1] = other;
    #1;
    if (each_runs !== 1 || each_last !== 11)
      $fatal(1, "a changed array ran its reader %0d times, read %0d", each_runs, each_last);

    // Arrays whose only reader reads the whole of them.
    pair = wide_each;
    sized = wide_sized;
    keyed = wide_keyed;
    #1;
    if (pair_runs !== 0 || sized_runs !== 0 || keyed_runs !== 0)
      $fatal(1, "arrays left as they were ran their readers %0d, %0d and %0d times", pair_runs, sized_runs, keyed_runs);
    wide_each[1] = '{3, 6};
    wide_sized = '{'{1, 7}, '{3, 4}};
    wide_keyed[5] = '{1, 8};
    pair = wide_each;
    sized = wide_sized;
    keyed = wide_keyed;
    #1;
    if (pair_runs !== 1 || pair_seen[1][$] !== 6)
      $fatal(1, "a changed fixed-size array ran its reader %0d times", pair_runs);
    if (sized_runs !== 1 || sized_seen[0][$] !== 7 || keyed_runs !== 1 || keyed_seen[5][$] !== 8)
      $fatal(1, "changed arrays ran their readers %0d and %0d times", sized_runs, keyed_runs);
    $display("All checks passed");
    $finish;
  end
endmodule

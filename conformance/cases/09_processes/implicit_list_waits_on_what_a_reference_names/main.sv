// An `@*` inside a task waits on the longest static prefix of each read (LRM
// 9.4.2.2, 11.5.3), and a `ref` formal names the storage its actual names (LRM
// 13.5.2), so a read through one waits on that storage and on nothing beside
// it: an element of a fixed-size array, a member of a structure, an element
// selected from an array the formal names, a formal handed on to another task.
// An element of a queue, a dynamic array or an associative array goes on being
// the storage the formal names while it lies in the array; a queue element
// keeps its identity when a value is pushed in front of it (LRM 7.10.3), and a
// dynamic array resized by `new[]` leaves the formal naming the element it had,
// which no later write of the array reaches (LRM 13.5.2). The event is a
// change in that storage's value (LRM 9.4.2), so each wait below runs once, for
// the one write that changes what its formal names.
module Top;
  typedef struct {
    int a;
    int b;
  } pair_t;

  int fixed[4];
  pair_t pairs[2];
  int rows[2][4];
  int handed[4];
  int q[$] = '{0, 1, 2, 3};
  int d[] = '{0, 1, 2, 3};
  int a[int] = '{0: 0, 1: 1, 2: 2, 3: 3};

  int fixed_woke, pair_woke, row_woke, handed_woke;
  int q_woke, d_woke, a_woke;
  int sink;

  task automatic watch_int(ref int r, ref int woke);
    forever begin
      @* sink = r;
      woke++;
    end
  endtask

  task automatic watch_member(ref pair_t r);
    forever begin
      @* sink = r.a;
      pair_woke++;
    end
  endtask

  task automatic watch_row(ref int r[4]);
    forever begin
      @* sink = r[1];
      row_woke++;
    end
  endtask

  task automatic hand_on(ref int r);
    watch_int(r, handed_woke);
  endtask

  initial begin
    fork
      watch_int(fixed[1], fixed_woke);
      watch_member(pairs[1]);
      watch_row(rows[0]);
      hand_on(handed[1]);
      watch_int(q[1], q_woke);
      watch_int(d[1], d_woke);
      watch_int(a[2], a_woke);
    join_none
    #1;
    // Writes beside what each formal names.
    fixed[0] = 5;
    pairs[0].a = 5;
    pairs[1].b = 5;
    rows[1][1] = 5;
    rows[0][2] = 5;
    handed[0] = 5;
    q.push_front(7);
    q[1] = 5;
    d = new[8];
    d[1] = 5;
    a[3] = 5;
    a.delete(0);
    #1;
    // Writes of the same value to it.
    fixed[1] = 0;
    pairs[1].a = 0;
    rows[0][1] = 0;
    handed[1] = 0;
    q[2] = 1;
    a[2] = 2;
    #1;
    // Writes that change it.
    fixed[1] = 6;
    pairs[1].a = 6;
    rows[0][1] = 6;
    handed[1] = 6;
    q[2] = 6;
    a[2] = 6;
    #1;
  end

  final begin
    if (fixed_woke !== 1)
      $fatal(1, "a wait through a fixed-size array element woke %0d times, expected 1",
             fixed_woke);
    if (pair_woke !== 1)
      $fatal(1, "a wait through a structure member woke %0d times, expected 1", pair_woke);
    if (row_woke !== 1)
      $fatal(1, "a wait on an element of an array a formal names woke %0d times, expected 1",
             row_woke);
    if (handed_woke !== 1)
      $fatal(1, "a wait through a formal handed on woke %0d times, expected 1", handed_woke);
    if (q_woke !== 1)
      $fatal(1, "a wait through a queue element woke %0d times, expected 1", q_woke);
    if (d_woke !== 0)
      $fatal(1, "a wait through a dynamic array element left behind woke %0d times, expected 0",
             d_woke);
    if (a_woke !== 1)
      $fatal(1, "a wait through an associative array entry woke %0d times, expected 1", a_woke);
    $display("All checks passed");
  end
endmodule

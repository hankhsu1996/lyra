// A read or a write of a member of a tagged union is checked against the tag
// the union holds (LRM 11.9), and a member is read or written only once every
// operand of the access has run: an assignment updates its target with the
// value its right-hand side evaluated to (LRM 10.4.1), an index selects where
// the write lands, and a method changing the member changes it when it is
// entered, once its arguments are evaluated (LRM 13.5). So an access whose own
// operand makes the member the one the union holds is consistent with the tag,
// though the union held another member when the statement was reached -- for a
// write of an element, of the whole member, and of an element an index
// computed, for a method changing the member, for a stream reading or writing
// elements of the member a computed range selects (LRM 11.4.14.4), and for a
// union in a module, in an object, in another tagged union and in an untagged
// one, packed or not. A read of the element the member's own size names reads
// the member it is a select of (LRM 7.10.1). A task that waits, entered on the
// object a member holds, runs on that object across its wait (LRM 13.3).
module Top;
  typedef int numbers_t[$];

  typedef union tagged {
    int i;
    string s;
    numbers_t qq;
  } choice_t;

  typedef union tagged {
    choice_t inner;
    int other;
  } outer_t;

  typedef union tagged packed {
    logic [7:0] a;
    logic [7:0] b;
  } bits_t;

  typedef union tagged {
    logic [3:0] n;
    logic [5:0] w;
  } narrow_t;

  typedef union {
    narrow_t held;
    int other;
  } over_t;

  class Holder;
    choice_t u;
  endclass

  class Counter;
    int n;

    task add(int k);
      #1;
      n = n + k;
    endtask
  endclass

  typedef union tagged {
    Counter c;
    int i;
  } counting_t;

  choice_t u;
  outer_t o;
  bits_t p;
  over_t ov;
  Holder h;
  counting_t counting;
  Counter counter;

  // Makes `u` hold the queue {1, 2} and answers `answer`.
  function automatic int to_numbers(int answer);
    u = tagged qq '{1, 2};
    return answer;
  endfunction

  function automatic numbers_t to_numbers_whole();
    u = tagged qq '{1, 2};
    return '{4, 4};
  endfunction

  function automatic int to_int(int answer);
    u = tagged i 0;
    return answer;
  endfunction

  function automatic int to_numbers_held(int answer);
    h.u = tagged qq '{1, 2};
    return answer;
  endfunction

  function automatic int to_numbers_inner(int answer);
    o = tagged inner (tagged qq '{1, 2});
    return answer;
  endfunction

  function automatic int to_bits(int answer);
    p = tagged a 8'h00;
    return answer;
  endfunction

  function automatic logic [3:0] to_narrow(logic [3:0] answer);
    ov.held = tagged n 4'h0;
    return answer;
  endfunction

  numbers_t element_written;
  numbers_t whole_written;
  numbers_t index_written;
  int int_written;
  numbers_t pushed;
  numbers_t inserted;
  numbers_t deleted;
  numbers_t held_pushed;
  numbers_t inner_pushed;
  logic [7:0] bit_written;
  logic [3:0] within_written;
  int last_read;
  logic [63:0] streamed_out;
  numbers_t streamed_in;
  int counted;

  initial begin
    u = tagged s "x";
    u.qq[0] = to_numbers(5);
    element_written = u.qq;

    u = tagged s "x";
    u.qq = to_numbers_whole();
    whole_written = u.qq;

    u = tagged s "x";
    u.qq[to_numbers(1)] = 7;
    index_written = u.qq;

    u = tagged s "x";
    u.i = to_int(5);
    int_written = u.i;

    u = tagged s "x";
    u.qq.push_back(to_numbers(3));
    pushed = u.qq;

    u = tagged s "x";
    u.qq.insert(to_numbers(0), 8);
    inserted = u.qq;

    u = tagged s "x";
    u.qq.delete(to_numbers(0));
    deleted = u.qq;

    h = new;
    h.u = tagged s "x";
    h.u.qq.push_back(to_numbers_held(3));
    held_pushed = h.u.qq;

    o = tagged other 0;
    o.inner.qq.push_back(to_numbers_inner(3));
    inner_pushed = o.inner.qq;

    p = tagged b 8'h00;
    p.a[to_bits(1)] = 1'b1;
    bit_written = p.a;

    ov.held = tagged w 6'h2a;
    ov.held.n = to_narrow(4'h3);
    within_written = ov.held.n;

    u = tagged qq '{1, 2, 3};
    last_read = u.qq[$];

    u = tagged s "x";
    streamed_out = {>> {u.qq with [to_numbers(0) +: 2]}};

    u = tagged s "x";
    {>> {u.qq with [to_numbers(0) +: 2]}} = 64'h0000_0004_0000_0005;
    streamed_in = u.qq;

    counter = new;
    counting = tagged c counter;
    counting.c.add(2);
    counting.c.add(3);
    counted = counting.c.n;
  end

  final begin
    if (element_written != numbers_t'{5, 2})
      $fatal(1, "a write of an element left %p, expected '{5, 2}",
             element_written);
    if (whole_written != numbers_t'{4, 4})
      $fatal(1, "a write of the whole member left %p, expected '{4, 4}",
             whole_written);
    if (index_written != numbers_t'{1, 7})
      $fatal(1, "a write of an element an index computed left %p, expected '{1, 7}",
             index_written);
    if (int_written != 5)
      $fatal(1, "a write of an int member left %0d, expected 5", int_written);
    if (pushed != numbers_t'{1, 2, 3})
      $fatal(1, "push_back left %p, expected '{1, 2, 3}", pushed);
    if (inserted != numbers_t'{8, 1, 2})
      $fatal(1, "insert left %p, expected '{8, 1, 2}", inserted);
    if (deleted != numbers_t'{2})
      $fatal(1, "delete left %p, expected '{2}", deleted);
    if (held_pushed != numbers_t'{1, 2, 3})
      $fatal(1, "push_back on a union in an object left %p, expected '{1, 2, 3}",
             held_pushed);
    if (inner_pushed != numbers_t'{1, 2, 3})
      $fatal(1, "push_back on a union in a union left %p, expected '{1, 2, 3}",
             inner_pushed);
    if (bit_written !== 8'h02)
      $fatal(1, "a write of a bit of a packed member left %h, expected 02",
             bit_written);
    if (within_written !== 4'h3)
      $fatal(1, "a write in a union in an untagged union left %h, expected 3",
             within_written);
    if (last_read != 3)
      $fatal(1, "the last element read %0d, expected 3", last_read);
    if (streamed_out !== 64'h0000_0001_0000_0002)
      $fatal(1, "a stream of a computed range read %h, expected 1 then 2",
             streamed_out);
    if (streamed_in != numbers_t'{4, 5})
      $fatal(1, "a stream into a computed range left %p, expected '{4, 5}",
             streamed_in);
    if (counted != 5)
      $fatal(1, "two waiting tasks entered on a member's object counted %0d, expected 5",
             counted);
    $display("All checks passed");
  end
endmodule

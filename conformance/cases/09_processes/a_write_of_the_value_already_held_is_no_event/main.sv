// Only a change of value resumes what waits on a variable (LRM 4.3, 9.4.2), so
// a write of the value it already holds resumes nothing, and one that differs
// in any position resumes it. The same holds however the write reaches the
// variable: by name, by nonblocking assignment, through a ref formal (LRM
// 13.5.2), through a ref port, and by writing its parts. It holds of a value of
// any singular type and any width, while a wait stands, and once one was made
// and ended. An event expression is singular (LRM 9.4.2), so a wait on an
// aggregate reads a member or an element of it, and a write of the whole
// aggregate resumes the waits on the parts it changed.
module Writer #(type T = int)(ref T target, input var T from, input logic go);
  always @(posedge go) target = from;
endmodule

// Waits says what waits on the variable, and nothing else does: waits an initial
// procedure makes, one that ends and one that stands; an always procedure whose
// event control names it; or one whose body reads it, under an implicit event
// control (LRM 9.4.2.2). What a body calls is no part of that control, so the
// count kept there is none of what the procedure waits for.
typedef enum { InitialWaits, NamedByAlways, ReadByAlways } waits_t;

module Watched #(
    type T = int, T First = T'(0), T Second = T'(0),
    waits_t Waits = InitialWaits, bit IsReal = 0)();
  T held;
  T next;
  logic go = 0;
  Writer #(T) writer(.target(held), .from(next), .go(go));
  int changes;
  bit resumed;

  function automatic void count();
    changes++;
  endfunction

  // Case equality tells an x from a z, and is of any type but a real (LRM
  // 11.4.5).
  if (IsReal) begin : g_equality
    function automatic bit same(T left, T right);
      return left == right;
    endfunction
  end else begin : g_equality
    function automatic bit same(T left, T right);
      return left === right;
    endfunction
  end

  if (Waits == NamedByAlways) begin : g_named
    always @(held) count();
  end
  if (Waits == ReadByAlways) begin : g_read
    T seen;
    always @* begin
      seen = held;
      count();
    end
  end

  task automatic write_through(ref T target, input T from);
    target = from;
  endtask

  task automatic write_as(int way, T value);
    next = value;
    #1;
    case (way)
      0: held = value;
      1: held <= value;
      2: write_through(held, value);
      default: go = 1;
    endcase
    #1 go = 0;
    #1;
  endtask

  initial begin
    held = First;
    #1;
    // A wait that ends, before any that stands.
    if (Waits == InitialWaits) begin
      fork
        begin
          @(held);
          resumed = 1;
        end
      join_none
    end
    #1 held = First;
    #1;
    if (resumed) $fatal(1, "%m: an equal write resumed a wait made once");
    held = Second;
    #1;
    if (Waits == InitialWaits && !resumed)
      $fatal(1, "%m: a change did not resume a wait made once");
    for (int way = 0; way < 4; way++) begin
      write_as(way, First);
      if (!g_equality.same(held, First))
        $fatal(1, "%m: way %0d did not write", way);
      write_as(way, First);
      write_as(way, Second);
      if (!g_equality.same(held, Second))
        $fatal(1, "%m: way %0d did not write back", way);
    end
    if (Waits == InitialWaits) begin
      fork
        forever begin
          @(held);
          count();
        end
      join_none
    end
    #1;
    for (int way = 0; way < 4; way++) begin
      changes = 0;
      write_as(way, Second);
      if (changes !== 0)
        $fatal(1, "%m: an equal write by way %0d was an event", way);
      write_as(way, First);
      if (changes !== 1 || !g_equality.same(held, First))
        $fatal(1, "%m: a change by way %0d was %0d events", way, changes);
      write_as(way, First);
      if (changes !== 1)
        $fatal(1, "%m: a second equal write by way %0d was an event", way);
      write_as(way, Second);
      if (changes !== 2 || !g_equality.same(held, Second))
        $fatal(1, "%m: a change back by way %0d was %0d events", way, changes);
    end
  end
endmodule

module Top;
  typedef struct {
    int number;
    string name;
  } record_t;
  typedef int list_t[$];
  typedef logic [7:0] bytes_t[4];

  for (genvar w = 0; w < 3; w++) begin : g_waits
    localparam waits_t Waits = waits_t'(w);
    Watched #(logic, 1'b0, 1'b1, Waits) one_bit();
    Watched #(logic [7:0], 8'h0x, 8'h0z, Waits) unknown();
    Watched #(bit [63:0], 64'd0, {1'b1, 63'd0}, Waits) word_wide();
    Watched #(logic [64:0], 65'd0, {1'b1, 64'd0}, Waits) past_a_word();
    Watched #(logic [4095:0], 4096'd0, {1'b1, 4095'd0}, Waits) last_word();
    Watched #(logic [4095:0], 4096'd0, 4096'd1, Waits) first_word();
    Watched #(real, 1.5, 2.5, Waits, 1) real_number();
    Watched #(string, "first", "second", Waits) text();
  end

  record_t record = '{1, "a"};
  bytes_t bytes = '{1, 2, 3, 4};
  list_t list = '{1, 2};
  int numbers, names, firsts, lasts, elements;
  always @(record.number) numbers++;
  always @(record.name) names++;
  always @(bytes[0]) firsts++;
  always @(bytes[3]) lasts++;
  always @(list[1]) elements++;

  task automatic expect_aggregates(
      string what, int number, int name, int first, int last, int element);
    #1;
    if (numbers != number || names != name || firsts != first || lasts != last
        || elements != element)
      $fatal(1, "%s: %0d %0d %0d %0d %0d, not %0d %0d %0d %0d %0d", what,
             numbers, names, firsts, lasts, elements, number, name, first, last,
             element);
  endtask

  task automatic write_record(ref record_t target, input record_t value);
    target = value;
  endtask

  initial begin
    #1;
    numbers = 0;
    names = 0;
    firsts = 0;
    lasts = 0;
    elements = 0;
    record = '{1, "a"};
    bytes = '{1, 2, 3, 4};
    list = '{1, 2};
    expect_aggregates("equal writes", 0, 0, 0, 0, 0);
    record <= '{1, "a"};
    bytes <= '{1, 2, 3, 4};
    write_record(record, '{1, "a"});
    expect_aggregates("equal writes by other ways", 0, 0, 0, 0, 0);
    record = '{1, "b"};
    bytes = '{1, 2, 3, 5};
    list = '{1, 3};
    expect_aggregates("one part changed", 0, 1, 0, 1, 1);
    write_record(record, '{2, "b"});
    bytes[0] = 7;
    list[1] = 3;
    expect_aggregates("the other part changed", 1, 1, 1, 1, 1);
  end

  // The two zeros compare equal and are two values of the type (IEEE 754), so a
  // write of one over the other leaves the one written, whoever waits.
  real zero = 0.0;
  real zero_seen;
  always @* zero_seen = zero;

  initial begin
    #1 zero = -0.0;
    #1;
    if ($realtobits(zero) != 64'h8000_0000_0000_0000)
      $fatal(1, "a negative zero was not written over a zero");
  end

  // Waits on an edge, on part of a value and on the whole of it, over writes
  // of the whole and of parts.
  logic [127:0] vector = 0;
  int whole, high, rises;
  always @(vector) whole++;
  always @(vector[127:64]) high++;
  always @(posedge vector[0]) rises++;

  initial begin
    #1;
    whole = 0;
    high = 0;
    rises = 0;
    vector = 0;
    #1 vector[0] = 0;
    #1 vector[127:64] = 0;
    #1;
    if (whole != 0 || high != 0 || rises != 0)
      $fatal(1, "equal writes were events: %0d %0d %0d", whole, high, rises);
    vector[0] = 1;
    #1;
    if (whole != 1 || high != 0 || rises != 1)
      $fatal(1, "a low bit was events: %0d %0d %0d", whole, high, rises);
    vector[100] = 1;
    #1;
    if (whole != 2 || high != 1 || rises != 1)
      $fatal(1, "a high bit was events: %0d %0d %0d", whole, high, rises);
    vector = vector;
    #1;
    if (whole != 2 || high != 1 || rises != 1)
      $fatal(1, "a whole equal write: %0d %0d %0d", whole, high, rises);
    vector = '0;
    #1;
    if (whole != 3 || high != 2 || rises != 1)
      $fatal(1, "a whole write was events: %0d %0d %0d", whole, high, rises);
    #150 $display("All checks passed");
  end
endmodule

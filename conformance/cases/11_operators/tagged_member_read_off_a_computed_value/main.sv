// A member of a tagged union is read with the usual dot notation wherever the
// union comes from, a value a function returns included, and the read is
// checked against that value's tag (LRM 11.9). The check is part of the read
// and no operand the source writes, so the value is computed once for both and
// the function's side effects occur as the source's evaluation has them (LRM
// 11.3.5): the function runs once per access -- for an unpacked union, a packed
// one, a union reached as a member of a structure a function returns, an
// element of an array of unions a function returns, and a member too large to
// copy whole. A union held by an object whose only handle a function returns is
// read while that object is still referred to (LRM 8.29): alone, beside an
// operand evaluated after it, as the index of a write, through a second object
// the first holds, and as a packed union.
module Top;
  typedef union tagged {
    int a;
    int b;
  } unpacked_choice_t;

  typedef union tagged packed {
    logic [7:0] a;
    logic [7:0] b;
  } packed_choice_t;

  typedef struct {
    int count;
    unpacked_choice_t choice;
  } holder_t;

  typedef unpacked_choice_t choices_t[2];

  typedef union tagged {
    int big[4096];
    int single;
  } large_choice_t;

  class Inner;
    unpacked_choice_t choice;
    function new(int value);
      choice = tagged a value;
    endfunction
  endclass

  class Holder;
    unpacked_choice_t choice;
    packed_choice_t packed_choice;
    int queue[$];
    Inner inner;
    function new(int value);
      choice = tagged a value;
      packed_choice = tagged b 8'(value);
      queue = '{value};
      inner = new(value + 1);
    endfunction
  endclass

  int calls;

  function automatic unpacked_choice_t make_unpacked();
    calls = calls + 1;
    return tagged b 11;
  endfunction

  function automatic packed_choice_t make_packed();
    calls = calls + 1;
    return tagged a 8'h22;
  endfunction

  function automatic holder_t make_holder();
    calls = calls + 1;
    return '{count: 1, choice: tagged a 33};
  endfunction

  function automatic choices_t make_choices();
    choices_t made;
    calls = calls + 1;
    made[0] = tagged a 44;
    made[1] = tagged b 55;
    return made;
  endfunction

  function automatic large_choice_t make_large();
    large_choice_t made;
    calls = calls + 1;
    made = tagged big '{default: 3};
    return made;
  endfunction

  function automatic Holder make_holder_object(int value);
    Holder made = new(value);
    return made;
  endfunction

  int unpacked_read;
  logic [7:0] packed_read;
  int nested_read;
  int element_read;
  int large_read;
  int alone_read;
  int object_sum;
  int queue_sum;
  int read_before_a_call;
  int written_at[2];
  int inner_read;
  logic [7:0] packed_object_read;
  int calls_seen;

  initial begin
    calls = 0;
    unpacked_read = make_unpacked().b;
    packed_read = make_packed().a;
    nested_read = make_holder().choice.a;
    element_read = make_choices()[1].b;
    large_read = make_large().big[3];
    alone_read = make_holder_object(41).choice.a;
    object_sum = make_holder_object(41).choice.a + make_holder_object(1).choice.a;
    queue_sum = make_holder_object(40).queue[$] + make_holder_object(2).queue[$];
    read_before_a_call = make_holder_object(30).choice.a + make_unpacked().b;
    written_at[make_holder_object(1).choice.a] = 7;
    inner_read = make_holder_object(50).inner.choice.a;
    packed_object_read = make_holder_object(8'h34).packed_choice.b;
    calls_seen = calls;
  end

  final begin
    if (unpacked_read !== 11)
      $fatal(1, "unpacked_read was %0d, expected 11", unpacked_read);
    if (packed_read !== 8'h22)
      $fatal(1, "packed_read was %h, expected 22", packed_read);
    if (nested_read !== 33)
      $fatal(1, "nested_read was %0d, expected 33", nested_read);
    if (element_read !== 55)
      $fatal(1, "element_read was %0d, expected 55", element_read);
    if (large_read !== 3)
      $fatal(1, "large_read was %0d, expected 3", large_read);
    if (alone_read !== 41)
      $fatal(1, "alone_read was %0d, expected 41", alone_read);
    if (object_sum !== 42)
      $fatal(1, "object_sum was %0d, expected 42", object_sum);
    if (queue_sum !== 42)
      $fatal(1, "queue_sum was %0d, expected 42", queue_sum);
    if (read_before_a_call !== 41)
      $fatal(1, "read_before_a_call was %0d, expected 41", read_before_a_call);
    if (written_at[1] !== 7)
      $fatal(1, "written_at[1] was %0d, expected 7", written_at[1]);
    if (inner_read !== 51)
      $fatal(1, "inner_read was %0d, expected 51", inner_read);
    if (packed_object_read !== 8'h34)
      $fatal(1, "packed_object_read was %h, expected 34", packed_object_read);
    if (calls_seen !== 6)
      $fatal(1, "the functions ran %0d times, expected 6", calls_seen);
    $display("All checks passed");
  end
endmodule

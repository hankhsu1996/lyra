// A write of some bits of a variable gives those bits the value and leaves
// every other bit as it stood, whatever the variable is wide and wherever in it
// the bits lie (LRM 11.5.1). A two-state variable given an x or a z holds 0
// there (LRM 6.11.2), and a four-state one holds it. The change is an event for
// a wait on any bit that changed and for none on the others, and a write of the
// value the bits already hold is an event for nobody (LRM 4.3, 9.4.2). The same
// holds of a variable written through a ref argument (LRM 13.5.2), of an
// element and of a member, and of a variable that is sampled (LRM 16.5.1). A
// variable a force holds shows the forced value until it is released and then
// what it is next given (LRM 10.6.2).
module Bits #(
    parameter type word_t = logic,
    parameter int WIDTH = 1,
    parameter int PART = 1,
    parameter bit FOUR_STATE = 1,
    parameter bit SAMPLED = 0
) ();
  typedef struct {
    int first;
    word_t bits;
    int last;
  } record_t;

  localparam int TOP = WIDTH - PART;
  localparam int MIDDLE = TOP / 2;

  word_t held;
  word_t elements[3];
  record_t records[2];
  word_t expected;

  int low_woken, top_woken, whole_woken, element_woken, member_woken;
  bit clk = 0;
  word_t before_the_clock;

  always @(held[PART-1:0]) low_woken++;
  always @(held[WIDTH-1-:PART]) top_woken++;
  always @(held) whole_woken++;
  always @(elements[1]) element_woken++;
  always @(records[1].bits) member_woken++;

  if (SAMPLED) begin : samples
    always @(posedge clk) before_the_clock = $sampled(held);
  end

  function automatic logic [PART-1:0] as_held(logic [PART-1:0] value);
    for (int i = 0; i < PART; i++)
      if (!FOUR_STATE && $isunknown(value[i])) value[i] = 1'b0;
    return value;
  endfunction

  // The value `into` should hold, made one bit at a time.
  function automatic word_t given(word_t into, int at, logic [PART-1:0] value);
    value = as_held(value);
    for (int i = 0; i < PART; i++) into[at+i] = value[i];
    return into;
  endfunction

  task automatic through_ref(ref word_t name, input int at,
                             input logic [PART-1:0] value);
    name[at+:PART] = value;
  endtask

  task automatic clear();
    held = '0;
    foreach (elements[i]) elements[i] = '0;
    foreach (records[i]) records[i] = '{7, '0, 9};
    #1;
    low_woken = 0;
    top_woken = 0;
    whole_woken = 0;
    element_woken = 0;
    member_woken = 0;
    expected = '0;
  endtask

  task automatic check(string what, int woken);
    if (held !== expected)
      $fatal(1, "%m %s: held %b, expected %b", what, held, expected);
    if (whole_woken !== woken)
      $fatal(1, "%m %s: %0d changes seen, expected %0d", what, whole_woken,
             woken);
  endtask

  task automatic write_everywhere(logic [PART-1:0] value);
    // What the bits hold is not what they are given, x and z included.
    bit changes = as_held(value) !== '0;

    clear();
    held[0+:PART] = value;
    expected = given('0, 0, value);
    #1 check("at the bottom", int'(changes));
    if (low_woken !== int'(changes))
      $fatal(1, "%m the low bits were seen to change %0d times", low_woken);
    if (WIDTH >= 2 * PART && top_woken !== 0)
      $fatal(1, "%m bits not written were seen to change");
    held[0+:PART] = value;
    #1 check("written again", int'(changes));

    clear();
    held[TOP+:PART] = value;
    expected = given('0, TOP, value);
    #1 check("at the top", int'(changes));
    if (top_woken !== int'(changes))
      $fatal(1, "%m the top bits were seen to change %0d times", top_woken);
    if (WIDTH >= 2 * PART && low_woken !== 0)
      $fatal(1, "%m bits not written were seen to change");

    // Every position, over bits that are all ones, so a bit cleared beside the
    // ones written is seen.
    for (int at = 0; at <= TOP; at++) begin
      held = '1;
      #1 held[at+:PART] = value;
      expected = given('1, at, value);
      #1;
      if (held !== expected)
        $fatal(1, "%m at %0d: held %b, expected %b", at, held, expected);
      held = '1;
      #1 through_ref(held, at, value);
      #1;
      if (held !== expected)
        $fatal(1, "%m by ref at %0d: held %b, expected %b", at, held,
               expected);
    end

    clear();
    elements[1][MIDDLE+:PART] = value;
    records[1].bits[MIDDLE+:PART] = value;
    expected = given('0, MIDDLE, value);
    #1;
    if (elements[0] !== '0 || elements[1] !== expected || elements[2] !== '0)
      $fatal(1, "%m elements were %p", elements);
    if (records[0].bits !== '0 || records[1].bits !== expected ||
        records[1].first !== 7 || records[1].last !== 9)
      $fatal(1, "%m records were %p", records);
    if (element_woken !== int'(changes) || member_woken !== int'(changes))
      $fatal(1, "%m the element was seen to change %0d times, the member %0d",
             element_woken, member_woken);

    // The whole of an element and of a member.
    expected = given('1, MIDDLE, value);
    elements[1] = expected;
    records[1].bits = expected;
    #1;
    if (elements[0] !== '0 || elements[1] !== expected || elements[2] !== '0)
      $fatal(1, "%m elements given whole were %p", elements);
    if (records[0].bits !== '0 || records[1].bits !== expected ||
        records[1].first !== 7 || records[1].last !== 9)
      $fatal(1, "%m records given whole were %p", records);
  endtask

  task automatic run();
    write_everywhere('1);
    write_everywhere({PART{2'b10}});
    write_everywhere('x);
    write_everywhere('z);
    write_everywhere('0);

    if (SAMPLED) begin
      clear();
      clk = 0;
      #1;
      held[MIDDLE+:PART] = '1;
      clk = 1;
      #1;
      if (before_the_clock !== '0)
        $fatal(1, "%m sampled %b, expected 0", before_the_clock);
      expected = given('0, MIDDLE, '1);
      if (held !== expected)
        $fatal(1, "%m sampled variable held %b, expected %b", held, expected);
    end

    clear();
    force held = '1;
    #1 held[0+:PART] = '0;
    #1;
    if (held !== {WIDTH{1'b1}}) $fatal(1, "%m forced value was %b", held);
    release held;
    held = '0;
    #1 held[TOP+:PART] = '1;
    expected = given('0, TOP, '1);
    #1;
    if (held !== expected)
      $fatal(1, "%m released: held %b, expected %b", held, expected);
  endtask
endmodule

module Top;
  Bits #(logic [6:0], 7, 3) logic7 ();
  Bits #(logic [7:0], 8, 8) logic8_all ();
  Bits #(logic [15:0], 16, 5) logic16 ();
  Bits #(logic [31:0], 32, 4) logic32 ();
  Bits #(logic [63:0], 64, 4) logic64 ();
  Bits #(logic [63:0], 64, 64) logic64_all ();
  Bits #(logic [63:0], 64, 33, 1, 1) logic64_sampled ();
  Bits #(logic [199:0], 200, 7) logic200 ();
  Bits #(logic [199:0], 200, 64) logic200_long ();
  Bits #(logic [199:0], 200, 90, 1, 1) logic200_longer ();
  Bits #(bit [4:0], 5, 1, 0) bit5 ();
  Bits #(bit [11:0], 12, 9, 0) bit12 ();
  Bits #(bit [28:0], 29, 17, 0, 1) bit29 ();
  Bits #(bit [63:0], 64, 1, 0) bit64 ();
  Bits #(bit [129:0], 130, 12, 0) bit130 ();

  initial begin
    logic7.run();
    logic8_all.run();
    logic16.run();
    logic32.run();
    logic64.run();
    logic64_all.run();
    logic64_sampled.run();
    logic200.run();
    logic200_long.run();
    logic200_longer.run();
    bit5.run();
    bit12.run();
    bit29.run();
    bit64.run();
    bit130.run();
    $display("All checks passed");
    $finish;
  end
endmodule

// A nonblocking assignment settles its value and which part it updates where
// the statement is executed, and the update is performed later (LRM 10.4.2),
// after every update an earlier statement scheduled (LRM 4.6). That holds
// however many such statements stand one after another, and whatever stands
// between two of them.
//
// Each task below executes one arrangement of neighbouring assignments, changes
// everything they read, waits for the updates to land, and checks each target.
module Top;
  typedef struct {
    logic [31:0] tag;
    logic [6:0] way;
    logic valid;
    string name;
  } entry_t;

  class Box;
    static int shared = 0;
    int held;
    function new(int held);
      this.held = held;
    endfunction
  endclass

  int checks = 0;

  function automatic void check(string what, int got, int expected);
    checks++;
    if (got !== expected)
      $fatal(1, "%s is %0d, expected %0d", what, got, expected);
  endfunction

  entry_t entries[4][4];
  int m[8];
  int calls = 0;
  int written_by_call = 0;
  int one = 0, two = 0, three = 0;

  // Each call answers one more than the last.
  function automatic int next();
    return calls++;
  endfunction

  // Schedules an update of its own before the statement calling it does.
  function automatic int schedules(int v);
    written_by_call <= v;
    one <= v + 1;
    return v + 2;
  endfunction

  // Every member of one element, reached by the same two indexes.
  task automatic members_of_one_element();
    int i = 1, j = 2;
    logic [31:0] tag = 32'hdead_beef;
    string name = "first";
    entries[i][j].tag <= tag;
    entries[i][j].way <= tag[6:0];
    entries[i][j].valid <= 1;
    entries[i][j].name <= name;
    entries[j][i].tag <= tag + 1;
    entries[j][i].name <= {name, name};
    i = 3; j = 3; tag = 0; name = "changed";
    #1;
    check("tag", entries[1][2].tag, 32'hdead_beef);
    check("way", entries[1][2].way, 7'h6f);
    check("valid", entries[1][2].valid, 1);
    check("name", entries[1][2].name == "first", 1);
    check("the other tag", entries[2][1].tag, 32'hdead_bef0);
    check("the other name", entries[2][1].name == "firstfirst", 1);
    check("an element not named", entries[3][3].tag === 'x, 1);
  endtask

  // Indexes that differ in one operator, constant, member or select.
  task automatic indexes_that_differ_a_little();
    struct {int low; int high;} at = '{0, 1};
    logic [7:0] both = 8'h32;
    int i = 5;
    foreach (m[k]) m[k] = -1;
    m[at.low] <= 10;
    m[at.high] <= 11;
    m[both[3:0]] <= 12;
    m[both[7:4]] <= 13;
    m[i - 1] <= 14;
    m[i] <= 15;
    m[i + 1] <= 16;
    m[i + 2] <= 17;
    i = 0; both = 0; at = '{7, 7};
    #1;
    foreach (m[k]) check($sformatf("m[%0d]", k), m[k], 10 + k);
  endtask

  // Values that differ only in what is done to the same operands.
  task automatic operations_on_the_same_operands();
    int x = -20, y = 3;
    logic [3:0] bits = 4'b01x1;
    logic [3:0] known = 4'b0101;
    m[0] <= x / y;
    m[1] <= x % y;
    m[2] <= x << y;
    m[3] <= x >> y;
    m[4] <= x >>> y;
    m[5] <= y ** y;
    m[6] <= {&known, |known, ^known, ~^known};
    m[7] <= {bits == known, bits === known, bits ==? known, bits !== known};
    x = 0; y = 1; bits = 0; known = 0;
    #1;
    check("quotient", m[0], -6);
    check("remainder", m[1], -2);
    check("shifted left", m[2], -160);
    check("shifted right", m[3], 536870909);
    check("shifted right, signed", m[4], -3);
    check("power", m[5], 27);
    check("reductions", m[6], 4'b0101);
    check("comparisons", m[7], 1);
  endtask

  // Something the next assignment reads changes between two of them.
  task automatic a_write_between();
    int i = 0, v = 1;
    foreach (m[k]) m[k] = 0;
    m[i] <= v;
    i = 1; v = 2;
    m[i] <= v;
    i++;
    m[i] <= v + 1;
    if (v == 2) v = 4;
    m[i + 1] <= v;
    begin
      m[i + 2] <= v + 1;
      v = 6;
    end
    m[i + 3] <= v;
    for (int k = 6; k < 8; k++) m[k] <= k + 1;
    #1;
    foreach (m[k]) check($sformatf("m[%0d] written between", k), m[k], k + 1);
  endtask

  // A call stands where a value or an index is read, and runs each time.
  task automatic a_call_in_a_value_or_an_index();
    foreach (m[k]) m[k] = -1;
    calls = 0;
    m[next()] <= 0;
    m[next()] <= 1;
    m[2] <= next();
    m[3] <= next();
    #1;
    foreach (m[k]) check("an index called for", m[k], k < 4 ? k : -1);

    // The call executes its own assignment after the first statement here and
    // before the last.
    one <= 1;
    two <= schedules(20);
    written_by_call <= 3;
    #1;
    check("one", one, 21);
    check("two", two, 22);
    check("written_by_call", written_by_call, 3);
  endtask

  // The last statement executed decides one target written several times, and
  // targets that read each other exchange values.
  task automatic one_target_several_times();
    one = 1; two = 2; three = 3;
    one <= two;
    two <= one;
    three <= 7;
    three <= 8;
    three[3:0] <= 9;
    #1;
    check("one", one, 2);
    check("two", two, 1);
    check("three", three, 9);
  endtask

  // Assignments due at another time stand among those due now.
  event told;
  int times_told = 0;
  always @(told) times_told++;
  task automatic a_control_between();
    one = 0; two = 0; three = 0;
    one <= 1;
    one <= #2 5;
    two <= 2;
    ->> told;
    two <= @(three) 6;
    three <= 3;
    #1;
    check("one", one, 1);
    check("two", two, 6);
    check("three", three, 3);
    check("times told", times_told, 1);
    #2;
    check("one later", one, 5);
  endtask

  // A target of several parts beside targets of one.
  logic carry;
  logic [7:0] sum;
  logic [8:0] whole;
  task automatic a_concatenation_beside_names();
    logic [7:0] a = 8'hf0, b = 8'h1f;
    {carry, sum} = 9'h055;
    whole <= {carry, sum};
    {carry, sum} <= a + b;
    one <= b;
    {two[7:0], two[15:8]} <= {a, b};
    a = 0; b = 0;
    #1;
    check("whole", whole, 9'h055);
    check("carry", carry, 1);
    check("sum", sum, 8'h0f);
    check("one", one, 8'h1f);
    check("two", two[15:0], 16'h1ff0);
  endtask

  // An index that names no element updates nothing, and its neighbours land.
  task automatic an_index_naming_nothing();
    logic [3:0] unknown = 'x;
    int past = 8;
    foreach (m[k]) m[k] = 0;
    m[1] <= 1;
    m[past] <= 2;
    m[unknown] <= 3;
    m[2] <= 4;
    #1;
    foreach (m[k])
      check("beside no element", m[k], k == 1 ? 1 : k == 2 ? 4 : 0);
  endtask

  // Values of every kind, small ones beside ones of thousands of bits.
  logic [3999:0] wide[3];
  logic [3999:0] wide_copy;
  real r;
  Box box, other;
  int q[$], d[];
  int copy[8];
  task automatic values_of_every_kind();
    logic [3999:0] v = {125{32'h1234_5678}};
    Box made = new(4);
    int source[$] = '{1, 2, 3};
    foreach (m[k]) m[k] = k * k;
    one <= 1;
    wide[0] <= v;
    wide[1] <= ~v;
    two <= 2;
    wide[2] <= v;
    wide_copy <= wide[2];
    r <= 0.5;
    box <= made;
    other <= made;
    Box::shared <= 6;
    q <= source;
    d <= source;
    copy <= m;
    three <= 3;
    v = 0; made = null; source = '{};
    foreach (m[k]) m[k] = 0;
    #1;
    check("one", one, 1);
    check("wide[0]", wide[0] === {125{32'h1234_5678}}, 1);
    check("wide[1]", wide[1] === ~{125{32'h1234_5678}}, 1);
    check("wide[2]", wide[2] === {125{32'h1234_5678}}, 1);
    check("wide_copy", wide_copy === 'x, 1);
    check("two", two, 2);
    check("r", r == 0.5, 1);
    check("box", box.held, 4);
    check("other", other == box, 1);
    check("shared", Box::shared, 6);
    check("q", q.size() == 3 && q[2] == 3, 1);
    check("d", d.size() == 3 && d[2] == 3, 1);
    foreach (copy[k]) check("copy", copy[k], k * k);
    check("three", three, 3);
  endtask

  // More of them than any one piece of work would hold.
  int many[100];
  task automatic a_long_run(int from);
    many[0] <= from + 0; many[1] <= from + 1; many[2] <= from + 2;
    many[3] <= from + 3; many[4] <= from + 4; many[5] <= from + 5;
    many[6] <= from + 6; many[7] <= from + 7; many[8] <= from + 8;
    many[9] <= from + 9; many[10] <= from + 10; many[11] <= from + 11;
    many[12] <= from + 12; many[13] <= from + 13; many[14] <= from + 14;
    many[15] <= from + 15; many[16] <= from + 16; many[17] <= from + 17;
    many[18] <= from + 18; many[19] <= from + 19; many[20] <= from + 20;
    many[21] <= from + 21; many[22] <= from + 22; many[23] <= from + 23;
    many[24] <= from + 24; many[25] <= from + 25; many[26] <= from + 26;
    many[27] <= from + 27; many[28] <= from + 28; many[29] <= from + 29;
    many[30] <= from + 30; many[31] <= from + 31; many[32] <= from + 32;
    many[33] <= from + 33; many[34] <= from + 34; many[35] <= from + 35;
    many[36] <= from + 36; many[37] <= from + 37; many[38] <= from + 38;
    many[39] <= from + 39; many[40] <= from + 40; many[41] <= from + 41;
    many[42] <= from + 42; many[43] <= from + 43; many[44] <= from + 44;
    many[45] <= from + 45; many[46] <= from + 46; many[47] <= from + 47;
    many[48] <= from + 48; many[49] <= from + 49; many[50] <= from + 50;
    // Written again at the far end of the run.
    many[0] <= from + 100; many[25] <= from + 125; many[50] <= from + 150;
    #1;
    for (int k = 0; k <= 50; k++)
      check("many", many[k], from + k + (k % 25 == 0 ? 100 : 0));
  endtask

  // A function returns before its updates land (LRM 13.4.4).
  function automatic int schedules_two(int v);
    one <= v;
    two <= v + 1;
    return one + two;
  endfunction

  // Whoever waits for one target finds it updated.
  int seen_one = 0, seen_two = 0;
  always @(one) seen_one = one;
  always @(two) seen_two = two;

  int in_program_first, in_program_second;
  InProgram in_reactive (in_program_first, in_program_second);

  initial begin
    members_of_one_element();
    indexes_that_differ_a_little();
    operations_on_the_same_operands();
    a_write_between();
    a_call_in_a_value_or_an_index();
    one_target_several_times();
    a_control_between();
    a_concatenation_beside_names();
    an_index_naming_nothing();
    values_of_every_kind();
    a_long_run(1000);
    a_long_run(-7);
    one = 1; two = 2;
    #1 check("read before the updates land", schedules_two(50), 3);
    check("one is not updated yet", one, 1);
    #1;
    check("one", one, 50);
    check("two", two, 51);
    check("seen_one", seen_one, 50);
    check("seen_two", seen_two, 51);
    check("a program's first", in_program_first, 5);
    check("a program's second", in_program_second, 6);
    $finish;
  end

  final begin
    if (checks !== 194) $fatal(1, "%0d checks ran, expected 194", checks);
    $display("All checks passed");
  end
endmodule

// A program's updates land in the Re-NBA region (LRM 24.3.1).
program InProgram (output int first, second);
  initial begin
    static int v = 5;
    first <= 0;
    first <= v;
    second <= v + 1;
    v = 0;
    // The simulation ends once a design's every program does (LRM 24.3).
    #1000;
  end
endprogram

// An unpacked structure crosses the DPI-C boundary as the C structure of its
// members, laid out as the C compiler lays one out (LRM Annex H.7.8): each
// member as an individual value of its type crosses (Table H.1), a packed one
// in canonical form (H.7.7, H.10.3), an unpacked array as a C array (H.7.3), a
// structure as its own C structure, and a string as `const char*` (H.8.10.1).
// An input structure is passed by a `const` pointer and an output or inout one
// by a pointer (H.8.4, H.8.7, H.8.8), so what the foreign side writes is the
// actual's value after the call.
module Top;
  typedef struct {
    int a;
    byte c;
  } inner_t;

  typedef struct {
    byte b;
    bit flag;
    shortint s;
    logic mark;
    int i;
    longint l;
    real r;
    shortreal f;
    bit [47:0] wide;
    logic [3:0] nibble;
    int row[3];
    inner_t inner;
    string name;
    chandle h;
  } record_t;

  // Each returns a mask with one bit per member the foreign side did not read
  // as expected, so a failure names the member.
  import "DPI-C" function int misread(input record_t r);
  import "DPI-C" function void advance(inout record_t r);
  import "DPI-C" function void make(input int seed, output record_t r);
  import "DPI-C" function chandle a_handle();
  import "DPI-C" function void free_handle(chandle h);

  record_t given, moved, made;
  int mask;

  initial begin
    given.b = -3;
    given.flag = 1'b1;
    given.s = -300;
    given.mark = 1'bx;
    given.i = 70000;
    given.l = 64'h1_0000_0001;
    given.r = 2.5;
    given.f = 0.25;
    given.wide = 48'h1234_5678_9abc;
    given.nibble = 4'b1z01;
    given.row = '{1, 2, 3};
    given.inner = '{a: 9, c: 4};
    given.name = "abc";
    given.h = a_handle();
    mask = misread(given);
    moved = given;
    advance(moved);
    make(5, made);
  end

  final begin
    if (mask !== 0) $fatal(1, "the foreign side misread members %b", mask);

    if (moved.b !== -2) $fatal(1, "moved.b was %0d, expected -2", moved.b);
    if (moved.flag !== 1'b0) $fatal(1, "moved.flag was %b, expected 0", moved.flag);
    if (moved.s !== -299) $fatal(1, "moved.s was %0d, expected -299", moved.s);
    if (moved.mark !== 1'b0) $fatal(1, "moved.mark was %b, expected 0", moved.mark);
    if (moved.i !== 70001) $fatal(1, "moved.i was %0d, expected 70001", moved.i);
    if (moved.l !== 64'h1_0000_0002) $fatal(1, "moved.l was %h", moved.l);
    if (moved.r != 5.0) $fatal(1, "moved.r was %f, expected 5", moved.r);
    if (moved.f != 0.5) $fatal(1, "moved.f was %f, expected 0.5", moved.f);
    if (moved.wide !== 48'h1234_5678_9abd) $fatal(1, "moved.wide was %h", moved.wide);
    if (moved.nibble !== 4'b10x1) $fatal(1, "moved.nibble was %b, expected 10x1", moved.nibble);
    if (moved.row[0] !== 3 || moved.row[1] !== 2 || moved.row[2] !== 1)
      $fatal(1, "moved.row was %p, expected '{3, 2, 1}", moved.row);
    if (moved.inner.a !== 10 || moved.inner.c !== 5)
      $fatal(1, "moved.inner was %p, expected '{10, 5}", moved.inner);
    if (moved.name != "abcd") $fatal(1, "moved.name was \"%s\", expected \"abcd\"", moved.name);
    if (moved.h != given.h) $fatal(1, "moved.h is not the handle it held");

    if (made.b !== 5 || made.s !== 50 || made.i !== 500 || made.l !== 5000)
      $fatal(1, "made's integers were %0d %0d %0d %0d", made.b, made.s, made.i, made.l);
    if (made.flag !== 1'b1 || made.mark !== 1'bz)
      $fatal(1, "made's bits were %b %b, expected 1 z", made.flag, made.mark);
    if (made.r != 5.5 || made.f != 0.5) $fatal(1, "made's reals were %f %f", made.r, made.f);
    if (made.wide !== 48'h0005_0000_0005) $fatal(1, "made.wide was %h", made.wide);
    if (made.nibble !== 4'bx101) $fatal(1, "made.nibble was %b, expected x101", made.nibble);
    if (made.row[0] !== 5 || made.row[1] !== 6 || made.row[2] !== 7)
      $fatal(1, "made.row was %p, expected '{5, 6, 7}", made.row);
    if (made.inner.a !== 15 || made.inner.c !== 6)
      $fatal(1, "made.inner was %p, expected '{15, 6}", made.inner);
    if (made.name != "made") $fatal(1, "made.name was \"%s\", expected \"made\"", made.name);
    if (made.h != null) $fatal(1, "made.h was not null");
    free_handle(given.h);
    $display("All checks passed");
  end
endmodule

// @remakes: $root Top
//
// The default a member of an unpacked structure type states changes, and
// nothing else. A variable of the type starts with that default (LRM 7.2.2),
// so the module declaring it means something else although no statement of it
// changed.

module Top;
  typedef struct {
    int a = 5;
  } s_t;
  s_t s;

  initial $display("%0d", s.a);
endmodule

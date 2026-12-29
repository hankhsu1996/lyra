// `vpi_handle_by_name` reaches a variable by its full name, or by the name it
// has within a scope it is handed (LRM 38.21), and reaches a part of one by
// the name the source would write for it: a member of a structure by the
// variable's name and each member's after it, an element of an array and a
// bit of a vector by the indices after it (LRM 37.17 detail 28). Each answers
// the full name that reaches it, its name -- the last identifier with the
// indices after it -- and its decompiled name, the whole of the way from the
// variable. A variable a generate block, a named block or a package declares
// is named through them. A full name may begin with `$root` (LRM 23.6), and an
// escaped identifier in one is written as the source writes it (LRM 5.6.1), so
// one spelled like an element or like a package's variable is neither, and the
// full name such a variable or member answers, one of an escaped package or
// block included, reaches it again. A name
// is answered again once a handle to it was released, and already while the
// design's variables are initialized, when every instance stands (LRM 3.12,
// 10.5). A name whose index lies outside the dimension it selects in names
// nothing (LRM 38.19), and so does a member no structure declares.
package P;
  int counter = 7;
endpackage

package \\P ;
  int counter = 8;
endpackage

package \odd.pkg ;
  int plain;
  int \odd.name ;
endpackage

module Top;
  import "DPI-C" context function int look();
  import "DPI-C" context function int finds(string name);

  typedef struct {
    integer i1;
    logic [1:4] vec[5:8];
    struct {
      shortint j1;
      byte b1;
    } inner1;
  } str_t;

  bit [7:0] arr1[1:4][9:15];
  str_t str1;
  logic [7:0] word;
  int \odd.name = 11;
  int \\slash = 13;
  int row[0:3] = '{20, 21, 22, 23};
  int \row[2] = 14;
  int \P::counter = 15;
  struct {
    int \odd.member ;
  } held = '{12};
  struct packed {
    logic [3:0] \odd.bits ;
    logic rest;
  } packed_held;
  int \odd.row [0:1];
  // A keyword is an identifier only while it is escaped (LRM 5.6.2).
  int \begin ;
  union {
    int \odd.arm ;
    int other;
  } either;
  union packed {
    logic [3:0] \odd.bits ;
    logic [3:0] rest;
  } packed_either;

  if (1) begin : \odd.block
    int \odd.name ;
  end
  initial begin : \odd.named
    static int \odd.name = 0;
  end

  for (genvar i = 0; i < 2; i++) begin : g
    int in_block = i;
  end

  int differences = -1;
  int found_by_initializer = finds("Top.g[1].in_block");

  initial begin : main
    static int kept;
    kept = 3;
    #1 differences = look();
  end

  final begin
    if (differences !== 0)
      $fatal(1, "the lookup found %0d differences", differences);
    if (found_by_initializer !== 1)
      $fatal(1, "a variable's initializer reached nothing by name");
    $display("All checks passed");
  end
endmodule

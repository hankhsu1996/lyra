// svDimensions has the meaning of $dimensions (LRM Annex H.12.2), which is how
// many dimensions an array has, packed and unpacked (LRM 20.7). The packed part
// of an open array is one dimension however many the actual declares (Annex
// H.12.2), an integer type of predefined width is a packed array of one
// dimension (LRM 20.7, Annex H.7.4), and a scalar and a real have none.
module Top;
  typedef struct packed {
    logic [2:0] x;
    logic y;
  } packed_t;

  import "DPI-C" function int count_vector(input logic [] a);
  import "DPI-C" function int count_vectors(input logic [] a[][]);
  import "DPI-C" function int count_one_bit_vectors(input bit [0:0] a[]);
  import "DPI-C" function int count_structures(input packed_t a[]);
  import "DPI-C" function int count_ints(input int a[]);
  import "DPI-C" function int count_bytes(input byte a[][][]);
  import "DPI-C" function int count_scalars(input logic a[]);
  import "DPI-C" function int count_scalar_rows(input bit a[][]);
  import "DPI-C" function int count_reals(input real a[]);

  logic [11:0] vector;
  logic [7:0] vectors[2][3];
  logic [3:0][7:0] vectors_of_two_dimensions[2][3];
  bit [0:0] one_bit_vectors[2];
  packed_t structures[2];
  int ints[4];
  int no_ints[];
  byte bytes[2][1][2];
  logic scalars[3];
  bit scalar_rows[2][2];
  real reals[2];

  task automatic expect_count(string what, int counted, int expected);
    if (counted !== expected)
      $fatal(1, "%s: %0d dimensions, expected %0d", what, counted, expected);
  endtask

  initial begin
    expect_count("logic [11:0]", count_vector(vector), 1);
    expect_count("logic [7:0] [2][3]", count_vectors(vectors), 3);
    expect_count("logic [3:0][7:0] [2][3]",
                 count_vectors(vectors_of_two_dimensions), 3);
    expect_count("bit [0:0] [2]", count_one_bit_vectors(one_bit_vectors), 2);
    expect_count("a packed structure [2]", count_structures(structures), 2);
    expect_count("int [4]", count_ints(ints), 2);
    expect_count("an empty int []", count_ints(no_ints), 2);
    expect_count("byte [2][1][2]", count_bytes(bytes), 4);
    expect_count("logic [3]", count_scalars(scalars), 1);
    expect_count("bit [2][2]", count_scalar_rows(scalar_rows), 2);
    expect_count("real [2]", count_reals(reals), 1);
    $display("All checks passed");
  end
endmodule

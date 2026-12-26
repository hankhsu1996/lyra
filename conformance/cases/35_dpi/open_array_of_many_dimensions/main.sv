// An open array may have any number of unpacked dimensions, and the foreign
// side reaches an element of one with more than three through the access
// functions that take one index per dimension as variable arguments (LRM
// Annex H.12.3, H.12.5, H.12.6), which serve an array of fewer dimensions too.
module Top;
  import "DPI-C" function int walk(input bit [31:0] a[][][][]);
  import "DPI-C" function void bump(inout logic [7:0] a[][][][]);
  import "DPI-C" function int count_set(input bit a[][][][][]);
  import "DPI-C" function void mark(output logic a[][][][]);
  import "DPI-C" function int first_of(input bit [31:0] a[]);

  bit [31:0] words[2][2][2][3];
  logic [7:0] bytes[2][1][2][2];
  bit bits[2][2][2][2][2];
  logic marks[1][2][1][2];
  bit [31:0] flat[4];
  int walked;
  int set;
  int first;

  initial begin
    foreach (words[i, j, k, l]) words[i][j][k][l] = i * 1000 + j * 100 + k * 10 + l;
    walked = walk(words);
    foreach (bytes[i, j, k, l]) bytes[i][j][k][l] = 8'(i * 8 + k * 2 + l);
    bytes[1][0][1][1] = 8'bxxxx_0000;
    bump(bytes);
    foreach (bits[i, j, k, l, m]) bits[i][j][k][l][m] = (i + j + k + l + m) % 2;
    set = count_set(bits);
    mark(marks);
    flat = '{7, 8, 9, 10};
    first = first_of(flat);
  end

  final begin
    if (walked !== 24) $fatal(1, "walk matched %0d elements, expected 24", walked);
    foreach (bytes[i, j, k, l])
      if (i == 1 && k == 1 && l == 1) begin
        if (bytes[i][j][k][l] !== 8'bxxxx_0000)
          $fatal(1, "bytes[1][0][1][1] was %b, expected xxxx0000", bytes[i][j][k][l]);
      end else if (bytes[i][j][k][l] !== 8'(i * 8 + k * 2 + l + 1))
        $fatal(1, "bytes[%0d][%0d][%0d][%0d] was %0d", i, j, k, l, bytes[i][j][k][l]);
    if (set !== 16) $fatal(1, "count_set reported %0d, expected 16", set);
    if (marks[0][0][0][0] !== 1'b1 || marks[0][0][0][1] !== 1'bz ||
        marks[0][1][0][0] !== 1'bx || marks[0][1][0][1] !== 1'b0)
      $fatal(1, "marks was %p", marks);
    if (first !== 7 + 8) $fatal(1, "first_of reported %0d, expected 15", first);
    $display("All checks passed");
  end
endmodule

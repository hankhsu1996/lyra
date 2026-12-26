// A dynamic array passed to a DPI-C import follows the rules of a native
// subroutine's arguments (LRM 35.6.1.1), where an unsized dimension matches a
// corresponding dimension of any size (LRM 7.7), so an array whose subarrays
// differ in size is an actual of an open array. Such an array has no C layout,
// so its address and size as a whole are 0, while each element it has still has
// an address, or a canonical value, at its own indices, and an index a subarray
// does not have answers NULL (LRM Annex H.12.4). A dimension of one range keeps
// answering the queries (Annex H.12.2). What the queries answer of the
// dimension the subarrays differ in the standard does not say, so the foreign
// side is told each size instead.
module Top;
  import "DPI-C" function int check_rows(input int a[][], input int sizes[]);
  import "DPI-C" function int check_blocks(input int a[][][]);
  import "DPI-C" function int check_descending(input byte a[][]);
  import "DPI-C" function int check_words(input logic [39:0] a[][]);
  import "DPI-C" function int check_names(input string a[][]);
  import "DPI-C" function void add_to_each(inout int a[][], input int sizes[]);
  import "DPI-C" function int check_even(input int a[][]);

  int rows[][];
  int row_sizes[3] = '{2, 0, 3};
  int queues[$][$];
  int queue_sizes[2] = '{1, 4};
  int blocks[][][];
  byte descending[2:1][];
  logic [39:0] words[][];
  string names[][];
  int even[][];

  int rows_wrong = -1;
  int queues_wrong = -1;
  int blocks_wrong = -1;
  int descending_wrong = -1;
  int words_wrong = -1;
  int names_wrong = -1;
  int even_wrong = -1;

  initial begin
    rows = new[3];
    foreach (rows[i]) begin
      rows[i] = new[row_sizes[i]];
      foreach (rows[i][j]) rows[i][j] = 100 * i + j + 1;
    end
    rows_wrong = check_rows(rows, row_sizes);

    queues = '{'{1}, '{101, 102, 103, 104}};
    queues_wrong = check_rows(queues, queue_sizes);

    // Both inner dimensions differ: blocks[0] is 2 rows of 1 and 3 elements,
    // blocks[1] has no row, and blocks[2] is one row of 2.
    blocks = new[3];
    blocks[0] = new[2];
    blocks[0][0] = new[1];
    blocks[0][1] = new[3];
    blocks[2] = new[1];
    blocks[2][0] = new[2];
    foreach (blocks[i, j, k]) blocks[i][j][k] = 100 * i + 10 * j + k + 1;
    blocks_wrong = check_blocks(blocks);

    descending[1] = '{11, 12, 13};
    descending[2] = '{21};
    descending_wrong = check_descending(descending);

    words = new[2];
    words[0] = '{40'h12_3456_789A};
    words[1] = '{40'hx, 40'hFE_0000_0001};
    words_wrong = check_words(words);

    names = new[2];
    names[0] = '{"a", "bc"};
    names[1] = '{"def"};
    names_wrong = check_names(names);

    add_to_each(rows, row_sizes);
    add_to_each(queues, queue_sizes);

    even = new[2];
    foreach (even[i]) begin
      even[i] = new[3];
      foreach (even[i][j]) even[i][j] = 3 * i + j + 1;
    end
    even_wrong = check_even(even);
  end

  final begin
    if (rows_wrong !== 0) $fatal(1, "check %0d of the rows failed", rows_wrong);
    if (queues_wrong !== 0)
      $fatal(1, "check %0d of the queues failed", queues_wrong);
    if (blocks_wrong !== 0)
      $fatal(1, "check %0d of the blocks failed", blocks_wrong);
    if (descending_wrong !== 0)
      $fatal(1, "check %0d of the descending array failed", descending_wrong);
    if (words_wrong !== 0)
      $fatal(1, "check %0d of the words failed", words_wrong);
    if (names_wrong !== 0)
      $fatal(1, "check %0d of the names failed", names_wrong);
    if (even_wrong !== 0)
      $fatal(1, "check %0d of the even rows failed", even_wrong);

    if (rows.size() !== 3 || rows[0].size() !== 2 || rows[1].size() !== 0 ||
        rows[2].size() !== 3)
      $fatal(1, "the rows came back as %p", rows);
    foreach (rows[i, j])
      if (rows[i][j] !== 100 * i + j + 1001)
        $fatal(1, "rows[%0d][%0d] came back as %0d", i, j, rows[i][j]);
    if (queues.size() !== 2 || queues[0].size() !== 1 || queues[1].size() !== 4)
      $fatal(1, "the queues came back as %p", queues);
    foreach (queues[i, j])
      if (queues[i][j] !== 100 * i + j + 1001)
        $fatal(1, "queues[%0d][%0d] came back as %0d", i, j, queues[i][j]);
    $display("All checks passed");
  end
endmodule

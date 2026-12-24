// LRM 7.7 forbids a dynamic array or a queue as the actual of an unsized
// `output` formal, and the front end accepts one. The nearest text the standard
// allows is the same call with an `inout` formal, whose foreign side writes into
// as much room as the actual has (Annex H.12). Lyra carries this one out so too:
// the foreign side sees the size the actual has as the call begins, and what it
// writes is the actual's value after the call, at that size. This case holds
// Lyra to that.
module Top;
  import "DPI-C" function void numbered(output int a[]);
  import "DPI-C" function void rows_numbered(output int a[][]);

  int grown[];
  int none[];
  int queued[$];
  int rows[][];

  initial begin
    grown = new[3];
    numbered(grown);
    numbered(none);
    queued = '{0, 0};
    numbered(queued);
    rows = new[2];
    foreach (rows[i]) rows[i] = new[2];
    rows_numbered(rows);
  end

  final begin
    if (grown.size() !== 3 || grown[0] !== 1 || grown[1] !== 2 ||
        grown[2] !== 3)
      $fatal(1, "a dynamic array came back as %p", grown);
    if (none.size() !== 0)
      $fatal(1, "an empty array came back holding %0d", none.size());
    if (queued.size() !== 2 || queued[0] !== 1 || queued[1] !== 2)
      $fatal(1, "a queue came back as %p", queued);
    if (rows.size() !== 2 || rows[0].size() !== 2 || rows[1].size() !== 2)
      $fatal(1, "an array of arrays came back as %p", rows);
    foreach (rows[i, j])
      if (rows[i][j] !== i * 2 + j + 1)
        $fatal(1, "rows[%0d][%0d] is %0d", i, j, rows[i][j]);
    $display("All checks passed");
  end
endmodule

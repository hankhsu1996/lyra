// An open array whose element is not integral crosses with each element as an
// individual value of its type crosses (LRM Annex H.7.3): a real as `double`,
// a shortreal as `float`, a string as `const char*` (H.8.10.1), a chandle as
// `void*` and a structure as its C structure (H.7.8). The elements lie in
// natural order, the lowest index of each dimension first, and the foreign side
// reaches them through the address of the array or of one element (H.12.4),
// the room an output or inout one has being the actual's (H.12.1).
module Top;
  typedef struct {
    int x;
    real y;
    string tag;
  } point_t;

  import "DPI-C" function real sum_weighted(input real r[]);
  import "DPI-C" function void halve(inout shortreal f[]);
  import "DPI-C" function int lengths(input string s[]);
  import "DPI-C" function void label(output string s[]);
  import "DPI-C" function void shift(inout point_t p[]);
  import "DPI-C" function int sum_x(input point_t g[][]);
  import "DPI-C" function int count_handles(input chandle h[], input chandle h0);
  import "DPI-C" function chandle a_handle();
  import "DPI-C" function void free_handle(chandle h);

  real reals[3];
  shortreal halves[1:0];
  string words[2:0];
  string labels[];
  point_t points[];
  point_t grid[2][2];
  chandle handles[3];
  chandle h0;
  real weighted;
  int length;
  int xs;
  int same;

  initial begin
    reals = '{1.0, 2.0, 4.0};
    weighted = sum_weighted(reals);
    halves = '{3.0, 5.0};
    halve(halves);
    // words[0] is the lowest index, so it is the first C element.
    words = '{"ccc", "bb", "a"};
    length = lengths(words);
    labels = new[3];
    label(labels);
    points = new[2];
    points[0] = '{x: 1, y: 0.5, tag: "p"};
    points[1] = '{x: 2, y: 1.5, tag: "q"};
    shift(points);
    foreach (grid[i, j]) grid[i][j] = '{x: i * 10 + j, y: 0.0, tag: ""};
    xs = sum_x(grid);
    h0 = a_handle();
    handles = '{h0, null, h0};
    same = count_handles(handles, h0);
  end

  final begin
    if (weighted != 1.0 * 1 + 2.0 * 2 + 4.0 * 3)
      $fatal(1, "the weighted sum was %f, expected 17", weighted);
    if (halves[1] != 1.0 || halves[0] != 2.5)
      $fatal(1, "halves was %p, expected '{1.0, 2.5}", halves);
    if (length !== 1 * 1 + 2 * 2 + 3 * 3)
      $fatal(1, "the weighted length was %0d, expected 14", length);
    if (labels.size() !== 3) $fatal(1, "labels has %0d elements", labels.size());
    if (labels[0] != "l0" || labels[1] != "l1" || labels[2] != "l2")
      $fatal(1, "labels was %p, expected '{\"l0\", \"l1\", \"l2\"}", labels);
    if (points[0].x !== 2 || points[0].y != 1.0 || points[0].tag != "p!")
      $fatal(1, "points[0] was %p", points[0]);
    if (points[1].x !== 3 || points[1].y != 2.0 || points[1].tag != "q!")
      $fatal(1, "points[1] was %p", points[1]);
    if (xs !== 1 * 0 + 2 * 1 + 3 * 10 + 4 * 11)
      $fatal(1, "the weighted grid total was %0d, expected 76", xs);
    if (same !== 2) $fatal(1, "%0d handles were the one handed in, expected 2", same);
    free_handle(h0);
    $display("All checks passed");
  end
endmodule

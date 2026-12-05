// A task's output formal of an unpacked structure or array type, or of an
// integral type wider than a machine word, is copied back to its actual when
// the task completes, whole, however long the task took; each enable copies
// back its own, so a task enabled once per iteration of a loop hands each
// iteration the value that enable produced, and a task that enables itself
// before completing hands each enable its own (LRM 13.3, 13.5).
module Top;
  typedef struct {
    int n;
    string s;
  } pair_t;

  task automatic make(input int i, output pair_t got, output int arr[2],
                      output logic [199:0] wide);
    #1;
    got = '{i, $sformatf("v%0d", i)};
    arr = '{i, i * 10};
    wide = {8'(i), 64'hz, 128'(i * 3)};
  endtask

  task automatic depth(input int n, output string trail,
                       output logic [129:0] sum);
    string inner;
    logic [129:0] below;
    #1;
    if (n == 0) begin
      trail = "0";
      sum = 130'b0;
    end else begin
      depth(n - 1, inner, below);
      trail = {inner, $sformatf("-%0d", n)};
      sum = below + (130'(n) << 100);
    end
  endtask

  int seen_n[3];
  string seen_s[3];
  int sums[3];
  logic [199:0] seen_wide[3];
  string trail;
  logic [129:0] sum;

  initial begin
    for (int i = 0; i < 3; i++) begin
      pair_t r;
      int a[2];
      logic [199:0] w;
      make(i + 1, r, a, w);
      seen_n[i] = r.n;
      seen_s[i] = r.s;
      sums[i] = a[0] + a[1];
      seen_wide[i] = w;
    end
    depth(3, trail, sum);
  end

  final begin
    for (int i = 0; i < 3; i++) begin
      if (seen_n[i] !== i + 1)
        $fatal(1, "seen_n[%0d] was %0d, expected %0d", i, seen_n[i], i + 1);
      if (seen_s[i] != $sformatf("v%0d", i + 1))
        $fatal(1, "seen_s[%0d] was %s", i, seen_s[i]);
      if (sums[i] !== (i + 1) * 11)
        $fatal(1, "sums[%0d] was %0d, expected %0d", i, sums[i], (i + 1) * 11);
      if (seen_wide[i] !== {8'(i + 1), 64'hz, 128'((i + 1) * 3)})
        $fatal(1, "seen_wide[%0d] was %h", i, seen_wide[i]);
    end
    if (trail != "0-1-2-3") $fatal(1, "trail was %s", trail);
    if (sum !== 130'(6) << 100) $fatal(1, "sum was %h", sum);
    $display("All checks passed");
  end
endmodule

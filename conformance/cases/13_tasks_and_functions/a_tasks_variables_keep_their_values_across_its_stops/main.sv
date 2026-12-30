// The variables of a task are the activation's own (LRM 6.21, 13.3.1): a
// formal starts at what the call handed it, a local at its declaration's
// value, and each holds what was last written to it across every stop of the
// task, whatever its type. The branches of a fork the task waits for write the
// same variables (LRM 9.3.2), a function it lends one to writes that one (LRM
// 13.5.2), and an activation inside another, or beside it, has its own.
class Box;
  int v;
  function new(int v);
    this.v = v;
  endfunction
endclass

module Top;
  typedef struct {
    int n;
    string s;
  } record_t;

  task automatic each_type(
      input int i, input logic [99:0] w, input real r, input string s,
      input Box b, input record_t rec, input int q[$], inout logic [7:0] io,
      output logic [3:0] unwritten, output string text, output int total);
    int local_i = i + 1;
    logic [99:0] local_w = ~w;
    real local_r = r * 2.0;
    string local_s = {s, "!"};
    Box local_b = b;
    record_t local_rec = rec;
    int local_q[$] = q;
    #1;
    i += 10;
    w[0] = 1'b1;
    r += 0.5;
    s = {s, "?"};
    b = new(b.v + 1);
    rec.n++;
    q.push_back(i);
    io = io ^ 8'hff;
    #1;
    if (local_i !== 6) $fatal(1, "local_i was %0d, expected 6", local_i);
    if (local_w !== {4'hf, 96'h0})
      $fatal(1, "local_w was %h, expected all ones above bit 96", local_w);
    if (local_r != 3.0) $fatal(1, "local_r was %f, expected 3.0", local_r);
    if (local_s != "abc!") $fatal(1, "local_s was %s, expected abc!", local_s);
    if (local_b.v !== 4) $fatal(1, "local_b.v was %0d, expected 4", local_b.v);
    if (local_rec.n !== 8 || local_rec.s != "rec")
      $fatal(1, "local_rec was '{%0d, %s}", local_rec.n, local_rec.s);
    if (local_q.size() !== 1)
      $fatal(1, "local_q held %0d items, expected 1", local_q.size());
    if (w !== {4'h0, 96'hffff_ffff_ffff_ffff_ffff_ffff})
      $fatal(1, "w was %h, expected all ones below bit 96", w);
    if (r != 2.0) $fatal(1, "r was %f, expected 2.0", r);
    text = {s, rec.s};
    total = i + b.v + rec.n + q[1];
  endtask

  // Its branches write one variable each and one between them, in turn.
  task automatic written_by_branches(output int total, output string text);
    int first = 1;
    int second = 2;
    int between = 0;
    string joined;
    fork
      begin
        #1 first = 10;
        #2 between = between * 3;
      end
      begin
        #2 second = 20;
        between = between + 5;
      end
      begin
        #4 joined = {joined, "z"};
      end
    join
    total = first + second + between;
    text = {joined, "."};
  endtask

  function automatic void add_to(ref int r, input int by);
    r += by;
  endfunction

  task automatic lends_to_a_function(output int total);
    int v = 1;
    int items[3] = '{1, 2, 3};
    add_to(v, 4);
    #1;
    add_to(items[2], v);
    #1;
    total = v + items[2];
  endtask

  // Each activation counts down in its own formal and adds its own local up.
  task automatic within_itself(input int depth, output int total);
    int mine = depth * 100;
    int inner = 0;
    if (depth > 0) begin
      #1;
      within_itself(depth - 1, inner);
    end
    #1;
    total = mine + inner + depth;
  endtask

  task automatic returns_early(input int limit, output int reached);
    for (int i = 0; i < 10; i++) begin
      int twice = i * 2;
      #1;
      reached = twice;
      if (i == limit) return;
    end
    reached = -1;
  endtask

  logic [7:0] io = 8'h0f;
  logic [3:0] unwritten = 4'h5;
  string text = "before";
  int total = -1;
  string branch_text = "before";
  int branch_total = -1;
  int lent_total = -1;
  int inner_total = -1;
  int beside[2] = '{-1, -1};
  time done_at[2] = '{-1, -1};

  initial begin
    automatic Box b = new(4);
    each_type(5, {4'h0, 96'hffff_ffff_ffff_ffff_ffff_ffff}, 1.5, "abc", b,
              '{8, "rec"}, '{7}, io, unwritten, text, total);
    if (b.v !== 4) $fatal(1, "the caller's handle moved to %0d", b.v);
    written_by_branches(branch_total, branch_text);
    lends_to_a_function(lent_total);
    within_itself(3, inner_total);
    fork
      begin
        returns_early(1, beside[0]);
        done_at[0] = $time;
      end
      begin
        returns_early(3, beside[1]);
        done_at[1] = $time;
      end
    join
    // Two units for the first task, four for the second, two for the third,
    // seven for the fourth.
    if (done_at[0] !== 17)
      $fatal(1, "the first returned at %0t, expected 17", done_at[0]);
    if (done_at[1] !== 19)
      $fatal(1, "the second returned at %0t, expected 19", done_at[1]);
  end

  final begin
    if (io !== 8'hf0) $fatal(1, "io was %h, expected f0", io);
    if (unwritten !== 4'hx)
      $fatal(1, "an output never written gave %b, expected x", unwritten);
    if (text != "abc?rec") $fatal(1, "text was %s, expected abc?rec", text);
    if (total !== 44) $fatal(1, "total was %0d, expected 44", total);
    if (branch_total !== 45)
      $fatal(1, "branch_total was %0d, expected 45", branch_total);
    if (branch_text != "z.")
      $fatal(1, "branch_text was %s, expected z.", branch_text);
    if (lent_total !== 13)
      $fatal(1, "lent_total was %0d, expected 13", lent_total);
    if (inner_total !== 606)
      $fatal(1, "inner_total was %0d, expected 606", inner_total);
    if (beside[0] !== 2) $fatal(1, "beside[0] was %0d, expected 2", beside[0]);
    if (beside[1] !== 6) $fatal(1, "beside[1] was %0d, expected 6", beside[1]);
    $display("All checks passed");
  end
endmodule

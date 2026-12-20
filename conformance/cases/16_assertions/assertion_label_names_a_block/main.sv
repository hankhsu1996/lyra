// A statement label creates a named block around the statement it labels, so
// the label names a scope rather than the assertion itself (LRM 16.3). An
// assertion states what the design is required to do and never drives it, so
// the logic beside a labelled one computes what it would compute without it
// -- at module level, inside a generate block, and inside a procedure alike.
//
// The statement stands inside that block wherever it is written, so `%m` in
// its action block prints the label's name below the scope around it (LRM
// 21.2.1.5): in either arm of an assert, in an assume and in a cover, at
// module level, in a generate block, in an interface and in a procedure. An
// assertion with no label adds no block, and prints the scope around it.
interface Probe (input logic clk);
  string where;

  i_check: assert property (@(posedge clk) 1'b1) where = $sformatf("%m");
endinterface

module Top;
  localparam bit Checked = 1'b1;

  logic clk;
  logic gate;
  // Given its value where it is declared rather than in a procedure: a
  // variable an always_ff procedure writes shall be written by no other
  // process (LRM 9.2.2.4), and a declaration assignment is not one.
  int ticks = 0;

  string where_assert;
  string where_fails;
  string where_assume;
  string where_cover;
  string where_generate;
  string where_procedure;
  string where_unlabeled;

  Probe probe (.clk(clk));

  initial begin
    clk = 1'b0;
    repeat (8) #5 clk = ~clk;
  end

  always_ff @(posedge clk) ticks <= ticks + 1;

  always_comb begin
    gate = (ticks >= 0);
    a_immediate: assert (gate);
    a_deferred: assert #0 (gate);
  end

  a_module_level: assert property (@(posedge clk) ticks >= 0)
    where_assert = $sformatf("%m");
  a_fails: assert property (@(posedge clk) ticks < 0)
    else where_fails = $sformatf("%m");
  m_module_level: assume property (@(posedge clk) ticks >= 0)
    where_assume = $sformatf("%m");
  c_module_level: cover property (@(posedge clk) ticks > 0)
    where_cover = $sformatf("%m");
  assert property (@(posedge clk) ticks >= 0)
    where_unlabeled = $sformatf("%m");

  if (Checked) begin : gen_checked
    a_in_generate: assert property (@(posedge clk) gate)
      where_generate = $sformatf("%m");
    else $error("gate was low at a clock edge");
  end

  always @(posedge clk) begin : run
    a_in_procedure: assert property (ticks >= 0)
      where_procedure = $sformatf("%m");
  end

  final begin
    if (ticks !== 4) $fatal(1, "ticks was %0d, expected 4", ticks);
    if (gate !== 1'b1) $fatal(1, "gate was %b, expected 1", gate);
    if (where_assert != "Top.a_module_level")
      $fatal(1, "an assert's pass action named '%s'", where_assert);
    if (where_fails != "Top.a_fails")
      $fatal(1, "an assert's fail action named '%s'", where_fails);
    if (where_assume != "Top.m_module_level")
      $fatal(1, "an assume's action named '%s'", where_assume);
    if (where_cover != "Top.c_module_level")
      $fatal(1, "a cover's action named '%s'", where_cover);
    if (where_generate != "Top.gen_checked.a_in_generate")
      $fatal(1, "an assert in a generate block named '%s'", where_generate);
    if (where_procedure != "Top.run.a_in_procedure")
      $fatal(1, "an assert in a procedure named '%s'", where_procedure);
    if (where_unlabeled != "Top")
      $fatal(1, "an unlabeled assert named '%s'", where_unlabeled);
    if (probe.where != "Top.probe.i_check")
      $fatal(1, "an assert in an interface named '%s'", probe.where);
    $display("All checks passed");
  end
endmodule

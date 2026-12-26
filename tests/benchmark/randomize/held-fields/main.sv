// @measure: run
// @work: call
//
// Each call draws the fields of an instruction whose registers keep off a list
// the object holds, one entry of which the program writes before each call. The
// constraints are the same at every call and what they read is not, which is
// what this costs past a case whose calls all ask one thing.
module Top;
  class Instruction;
    rand bit [4:0] rd, rs1, rs2;
    rand bit [11:0] imm;
    rand bit has_rd;
    bit [4:0] reserved[4] = '{0, 2, 3, 4};
    constraint kept_off { has_rd -> !(rd inside {reserved}); }
    constraint apart { rs1 != rs2; }
    constraint aligned { imm[1:0] == 0; }
  endclass

  initial begin
    int num_calls;
    int drawn;
    int all_one;
    automatic Instruction t = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    drawn = 0;
    all_one = 0;
    for (int n = 0; n < num_calls; n++) begin
      t.reserved[1] = 5'(n);
      if (t.randomize()) drawn++;
      if (t.rd == 1 && t.rs1 == 1 && t.imm == 4 && t.has_rd) all_one++;
    end

    $display("held-fields done: drawn=%0d all_one=%0d", drawn, all_one);
    $finish;
  end
endmodule

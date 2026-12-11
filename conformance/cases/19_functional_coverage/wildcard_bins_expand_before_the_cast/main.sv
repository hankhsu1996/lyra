// The x, z and ? bits of a wildcard bin's value match 0 and 1 alike, whatever
// type the coverpoint compares at: the value is expanded first, and only then
// cast to that type (LRM 19.5.4, 19.5.7). Each coverpoint below is two-state,
// so a cast made before the expansion would turn every ? into a 0. A cast the
// bin's value writes is part of the value, so it comes first.
module Top;
  typedef enum bit [1:0] {A, B, C, D} letter_t;
  typedef bit [3:0] nibble_t;
  bit [3:0] v;
  letter_t l;

  covergroup cg;
    unwritten: coverpoint v {
      wildcard bins top = {4'b11??};
      bins zero = {0};
    }
    bit [3:0] written: coverpoint v {
      wildcard bins top = {4'b11??};
      bins zero = {0};
    }
    wider: coverpoint v {
      wildcard bins top = {8'b0000_11??};
      bins zero = {0};
    }
    letters: coverpoint l {
      wildcard bins upper = {2'b1?};
      bins first = {A};
    }
    steps: coverpoint v {
      wildcard bins rise = (4'b00?? => 4'b11??);
      bins zero = {0};
    }
    // The written cast makes the value 4'b1100, which neither sample is.
    written_cast: coverpoint v {
      wildcard bins top = {nibble_t'(4'b11??)};
      bins one = {1};
    }
    // The written cast makes the value 2'b10, C, which the sample D is not.
    letters_cast: coverpoint l {
      wildcard bins upper = {letter_t'(2'b1?)};
      bins last = {D};
    }
  endgroup

  cg g = new;

  initial begin
    v = 4'b0001; l = D; g.sample();
    v = 4'b1101; g.sample();
    // Each coverpoint hits one of its two bins.
    if (g.unwritten.get_inst_coverage() != 50.0)
      $fatal(1, "unwritten's coverage was %0f",
             g.unwritten.get_inst_coverage());
    if (g.written.get_inst_coverage() != 50.0)
      $fatal(1, "written's coverage was %0f", g.written.get_inst_coverage());
    if (g.wider.get_inst_coverage() != 50.0)
      $fatal(1, "wider's coverage was %0f", g.wider.get_inst_coverage());
    if (g.letters.get_inst_coverage() != 50.0)
      $fatal(1, "letters' coverage was %0f", g.letters.get_inst_coverage());
    if (g.steps.get_inst_coverage() != 50.0)
      $fatal(1, "steps' coverage was %0f", g.steps.get_inst_coverage());
    if (g.written_cast.get_inst_coverage() != 50.0)
      $fatal(1, "written_cast's coverage was %0f",
             g.written_cast.get_inst_coverage());
    if (g.letters_cast.get_inst_coverage() != 50.0)
      $fatal(1, "letters_cast's coverage was %0f",
             g.letters_cast.get_inst_coverage());
    $display("All checks passed");
  end
endmodule

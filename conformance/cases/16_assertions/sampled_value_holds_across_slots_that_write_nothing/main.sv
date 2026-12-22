// The sampled value of a variable in a time slot is its value when the slot
// began (LRM 16.5.1), however long ago it was last written and however little
// of it a write reaches.
//
// One procedure writes a few bits of a wide vector, three elements of an
// unpacked array and a whole scalar at most positive edges, and leaves all
// three alone at every third. It reads each sampled value before its writes
// and again after them, so both reads see the slot's own writes or none, and
// it compares them with copies it made of each variable at the end of the slot
// before. Nothing else writes the variables, so every check holds whatever
// order the procedures of a slot run in.
module Top;
  logic clk = 0;
  int edges = 0;
  int wrong = 0;

  logic [199:0] wide = '0;
  int elements[8] = '{default: 0};
  int whole = 0;

  logic [199:0] wide_began = '0;
  int elements_began[8] = '{default: 0};
  int whole_began = 0;

  always #5 clk = ~clk;

  // The positions are automatic, so a sampled value reads them as they are
  // now (LRM 16.5.1), and selects the part this slot writes.
  function automatic void check_began();
    int bit_at = 130 + edges;
    int element_at = edges % 8;
    if ($sampled(wide) !== wide_began) wrong = wrong + 1;
    if ($sampled(wide[bit_at]) !== wide_began[bit_at]) wrong = wrong + 1;
    if ($sampled(elements) != elements_began) wrong = wrong + 1;
    if ($sampled(elements[element_at]) != elements_began[element_at]) wrong = wrong + 1;
    if ($sampled(whole) != whole_began) wrong = wrong + 1;
  endfunction

  always @(posedge clk) begin
    edges = edges + 1;
    check_began();
    if (edges % 3 != 2) begin
      wide[130+edges] = 1'b1;
      wide[3] = ~wide[3];
      elements[edges%8] = edges;
      elements[(edges+3)%8] = edges + 100;
      elements[(edges+5)%8] = edges + 200;
      whole = edges;
    end
    check_began();
    wide_began = wide;
    elements_began = elements;
    whole_began = whole;
  end

  initial begin
    #100;
    $finish;
  end

  final begin
    if (edges < 9) $fatal(1, "the clock reached %0d positive edges, expected 9", edges);
    if (wrong != 0) $fatal(1, "%0d sampled values were not what their slot began with", wrong);
    $display("All checks passed");
  end
endmodule

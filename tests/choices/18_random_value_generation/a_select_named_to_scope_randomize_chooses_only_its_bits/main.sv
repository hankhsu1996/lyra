// The scope randomize function is handed a list of variable identifiers (LRM
// 18.12), and the front end Lyra pins accepts a select of one as an extension.
// Lyra chooses exactly what the select names and keeps the rest of the variable
// as it was, an unknown bit included: a bit of a packed vector, a member of a
// packed structure, a bit inside an element of an unpacked array, and an
// element of one. Two selects of one variable listed together choose both.
module Top;
  typedef struct packed {
    logic [3:0] hi;
    logic [3:0] lo;
  } nibbles_t;

  logic [7:0] vector;
  logic [7:0] unknown;
  nibbles_t nibbles;
  logic [7:0] lanes[4];
  int words[3];

  class Item;
    int x;
  endclass
  Item none;

  initial begin
    int answered;
    vector = 8'hA4;
    nibbles = 8'h30;
    lanes = '{8'h11, 8'h22, 8'h0F, 8'h44};
    words = '{1, 2, 3};

    answered = std::randomize(vector[0]) with { vector[0] == 1'b1; };
    if (answered !== 1) $fatal(1, "a bit of a vector answered %0d", answered);
    if (vector !== 8'hA5) $fatal(1, "a bit of a vector left %h", vector);

    answered = std::randomize(vector[1], vector[6])
        with { vector[1] == 1'b1; vector[6] == 1'b1; };
    if (answered !== 1) $fatal(1, "two bits of a vector answered %0d", answered);
    if (vector !== 8'hE7) $fatal(1, "two bits of a vector left %h", vector);

    answered = std::randomize(unknown[0]) with { unknown[0] == 1'b1; };
    if (answered !== 1) $fatal(1, "a bit of an unknown answered %0d", answered);
    if (unknown !== 8'bxxxxxxx1)
      $fatal(1, "a bit of an unknown left %b", unknown);

    answered = std::randomize(nibbles.lo) with { nibbles.lo == 4'h9; };
    if (answered !== 1) $fatal(1, "a packed member answered %0d", answered);
    if (nibbles !== 8'h39) $fatal(1, "a packed member left %h", nibbles);

    answered = std::randomize(lanes[2][7]) with { lanes[2][7] == 1'b1; };
    if (answered !== 1) $fatal(1, "a bit of an element answered %0d", answered);
    if (lanes[0] !== 8'h11 || lanes[1] !== 8'h22 || lanes[2] !== 8'h8F ||
        lanes[3] !== 8'h44)
      $fatal(1, "a bit of an element left %p", lanes);

    answered = std::randomize(words[1]) with { words[1] == 9; };
    if (answered !== 1) $fatal(1, "an element answered %0d", answered);
    if (words[0] !== 1 || words[1] !== 9 || words[2] !== 3)
      $fatal(1, "an element left %p", words);

    // What the select leaves out is state, so a guard reading only that is
    // evaluated before anything is chosen and may keep a constraint that cannot
    // be evaluated from being stated (LRM 18.5.12).
    vector = 8'h30;
    answered = std::randomize(vector[0], vector[2]) with {
      if (vector[7:4] == 4'h2 && none.x == 1) vector[2] == 1'b0;
      else vector[2] == 1'b1;
      vector[3:0] == 4'b0101;
    };
    if (answered !== 1) $fatal(1, "a held part in a guard answered %0d", answered);
    if (vector !== 8'h35) $fatal(1, "a held part in a guard left %h", vector);

    $display("All checks passed");
  end
endmodule

// A method a constraint calls reads the value it acts on. What it reads of a
// string or an array -- characters, keys, a length -- is never a value the
// call chooses (LRM 18.4), so the call reads it as it is, and a position such
// a read computes is one the call holds. An integral value a method acts on,
// an enumeration it steps from, is chosen before the call, as a function's
// argument is (LRM 18.5.11).
module Top;
  typedef enum bit [1:0] {
    A,
    B,
    C,
    D
  } letter_t;

  // An associative array's keys, asked at a key the constraint states.
  class Keys;
    int cfg[int];
    rand bit present;
    constraint asked { present == cfg.exists(3); }
    function new();
      cfg[3] = 1;
      cfg[7] = 2;
    endfunction
  endclass

  // Keys asked at a key the call chooses first; the answer may leave the
  // call's constraint unsatisfied.
  class ChosenKey;
    int cfg[int];
    rand int key;
    constraint c {
      key inside {[0:9]};
      cfg.exists(key);
    }
    function new();
      cfg[3] = 1;
      cfg[7] = 2;
    endfunction
  endclass

  // A string's length, as a position in an array keyed by any integral value
  // and as the row a uniqueness constraint names.
  class Lengths;
    string s;
    int tbl[*];
    rand int x;
    rand bit [3:0] rows[3][2];
    constraint read { x == tbl[s.len()]; }
    constraint distinct { unique {rows[s.len()]}; }
    function new();
      s = "ab";
      tbl[2] = 7;
    endfunction
  endclass

  // An enumeration value a method steps from.
  class Steps;
    rand letter_t at;
    rand letter_t after;
    constraint c {
      at != D;
      after == at.next();
    }
  endclass

  int answered;

  initial begin
    Keys keys;
    ChosenKey chosen_key;
    Lengths lengths;
    Steps steps;
    keys = new;
    chosen_key = new;
    lengths = new;
    steps = new;

    for (int n = 0; n < 20; n++) begin
      keys.present = 0;
      answered = keys.randomize();
      if (answered !== 1) $fatal(1, "a key's call answered %0d", answered);
      if (keys.present !== 1) $fatal(1, "a present key was read as absent");
      if (keys.cfg.size() !== 2) $fatal(1, "the keys asked number %0d", keys.cfg.size());

      chosen_key.key = 0;
      answered = chosen_key.randomize();
      if (answered === 1 && !(chosen_key.key inside {3, 7}))
        $fatal(1, "the array was asked at key %0d", chosen_key.key);

      lengths.x = 0;
      lengths.rows = '{default: '{default: 0}};
      answered = lengths.randomize();
      if (answered !== 1) $fatal(1, "a length's call answered %0d", answered);
      if (lengths.x !== 7) $fatal(1, "tbl[s.len()] was read as %0d", lengths.x);
      if (lengths.rows[2][0] === lengths.rows[2][1])
        $fatal(1, "row 2 holds %0d twice", lengths.rows[2][0]);

      steps.at = A;
      answered = steps.randomize();
      if (answered !== 1) $fatal(1, "an enumeration's call answered %0d", answered);
      if (steps.after !== steps.at.next())
        $fatal(1, "%s stepped to %s", steps.at.name(), steps.after.name());
    end
    $display("All checks passed");
  end
endmodule

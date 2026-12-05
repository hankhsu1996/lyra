// A constraint reads the state variables it names as their current values (LRM
// 18.5). A member of an unpacked union reads the union's one storage as the
// member's type (LRM 7.3), so a constraint naming one reads what was last
// written through that member, whether the union is a variable of the object,
// a member of a structure of it, one of an object a handle of it names, or
// tagged (LRM 7.3.2); and a select of the member reads its bits. A soft
// constraint reads them the same way (LRM 18.5.13), and so a character of a
// string and an element an associative array keeps under a string.
module Top;
  typedef union {
    int whole;
    bit [31:0] bits;
  } word_t;

  typedef struct {
    word_t word;
    int after;
  } held_t;

  typedef union tagged {
    int number;
    bit [7:0] narrow;
  } choice_t;

  class Box;
    word_t word;
  endclass

  class Draw;
    rand int sum;
    rand bit picked;
    rand int loose;
    word_t word;
    held_t held;
    choice_t choice;
    Box box;
    string name = "A";
    int counts[string];
    string key = "k";
    constraint from_state {
      sum == word.whole + held.word.whole + choice.number + box.word.whole;
      picked == word.bits[3];
    }
    constraint softly {
      soft loose == word.whole + choice.number + name[0] + counts[key];
    }
  endclass

  initial begin
    Draw d;
    int answered;
    d = new;
    d.word.whole = 5;
    d.held.word.whole = 7;
    d.held.after = 100;
    d.choice = tagged number 11;
    d.box = new;
    d.box.word.whole = 100;
    d.counts["k"] = 3;
    answered = d.randomize();
    if (answered !== 1) $fatal(1, "randomize answered %0d", answered);
    if (d.sum !== 123) $fatal(1, "the members read as %0d", d.sum);
    if (d.loose !== 84) $fatal(1, "a soft constraint read %0d", d.loose);
    if (d.picked !== 1'b0) $fatal(1, "a bit of a member read as %b", d.picked);
    d.word.bits = 32'h8;
    answered = d.randomize();
    if (answered !== 1) $fatal(1, "randomize answered %0d again", answered);
    if (d.picked !== 1'b1) $fatal(1, "a bit of a member read as %b again", d.picked);
    $display("All checks passed");
  end
endmodule

// LRM 18.5.11 has a variable a function is handed set "an implicit variable
// ordering or priority", and solves the constraints naming only variables of
// higher priority first, without saying which variables are of lower priority
// than the argument. Lyra reads it of the variables the constraint reading the
// answer chooses, and of no other: a variable the answer never meets is of no
// priority against the argument, so a constraint tying the two is solved with
// the argument and holds of the value chosen for it. Were every other variable
// of lower priority, the argument would be chosen without that constraint, and
// a call would fail wherever the value chosen leaves the other variable none:
// `tie` below allows nine of the fifteen values of `operand`, and `apart` one
// of the three values of `d`.
class Tied;
  rand bit [3:0] operand;
  rand bit [4:0] tag;
  rand bit [1:0] c;

  function bit [4:0] got(bit [3:0] o);
    return 5'(o) + 9;
  endfunction

  constraint answer { operand != 15; tag == got(operand); }
  constraint tie {
    c != 2;
    (c == 0) -> operand inside {[0:3]};
    (c == 1) -> operand inside {[4:7]};
    (c == 3) -> operand == 12;
  }
endclass

class Holder;
  rand bit [3:0] many[2];
endclass

// The tie is a uniqueness whose array waits for an answer of its own, so it is
// stated only once `k` is chosen, and `d` is not chosen before that.
class Waiting;
  rand bit k;
  rand bit [3:0] d;
  rand bit [3:0] after_d;
  rand Holder one = new;
  rand Holder two = new;

  function Holder picked(bit w);
    return w ? two : one;
  endfunction
  function bit [3:0] plus_one(bit [3:0] w);
    return w + 1;
  endfunction

  constraint ranges {
    k == 1;
    d inside {[3:5]};
    two.many[0] == 3;
    two.many[1] == 4;
    one.many[0] == 5;
  }
  constraint apart { unique {d, picked(k).many}; }
  constraint answer { after_d == plus_one(d); }
endclass

module Top;
  initial begin
    Tied tied;
    Waiting waiting;
    tied = new;
    waiting = new;
    repeat (140) begin
      if (tied.randomize() !== 1) $fatal(1, "a tied argument failed the call");
      if (tied.tag !== 5'(tied.operand) + 9 || tied.c == 2)
        $fatal(1, "c %0d, operand %0d, tag %0d", tied.c, tied.operand,
               tied.tag);
    end
    repeat (40) begin
      waiting.k = 0;
      if (waiting.randomize() !== 1)
        $fatal(1, "an argument in a set waiting for an array failed the call");
      if (waiting.d !== 5 || waiting.after_d !== 6)
        $fatal(1, "d %0d, after_d %0d", waiting.d, waiting.after_d);
    end
    $display("All checks passed");
  end
endmodule

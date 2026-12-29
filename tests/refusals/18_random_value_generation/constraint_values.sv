module Top;
  class Reals;
    rand int a;
    rand int b;
    rand real chosen;
    real held = 3;
    string text = "x";
    constraint c_text {(text == "x") -> a > 1;}
    constraint c_tolerance {a inside {[8 +%- 10]};}
    constraint c_compared {a > held;}  // refused: a conversion to or from a type that is not integral in a constraint is not yet supported
    constraint c_named {held > 0.5;}  // refused: a variable that is not integral in a constraint is not yet supported
    constraint c_chosen {chosen > 0.5;}  // refused: a variable that is not integral in a constraint is not yet supported
    constraint c_computed {$sqrt(a) == 3.0;}  // refused: a value that is not integral in a constraint is not yet supported
    constraint c_matched {b == (a matches 3 ? 1 : 2);}  // refused: a pattern-matching condition in a constraint is not yet supported
    constraint c_around {a inside {[b +%- 10]};}  // refused: a relative tolerance range a random variable decides in a constraint is not yet supported
  endclass

  Reals reals = new;
  initial void'(reals.randomize());
endmodule

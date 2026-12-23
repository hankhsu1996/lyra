// @rejected:
//
// Two specializations of a class are one type only where their type parameters
// are matching types (LRM 8.25), and the standard does not say whether queues of
// two bounds match: two arrays match when they are the same kind of array of
// matching elements, a fixed-size one of the same range too, with no word of a
// queue's bound (LRM 6.22.1). What a class of one bound does with its own
// variable differs from what a class of another does (LRM 7.10.5), so Lyra
// takes the two bounds as types that are equivalent and do not match, in the
// front end it pins. The two classes are then two types, and a handle of the one
// is assigned to no variable of the other (LRM 6.22.3).
module Top;
  typedef int narrow_q [$:1];
  typedef int wide_q [$:3];

  class Box #(type T = int);
    T value;
  endclass

  Box#(narrow_q) narrow;
  Box#(wide_q) wide;

  initial begin
    narrow = new;
    wide = narrow;
    $display("a handle of one specialization reached a variable of the other");
  end
endmodule

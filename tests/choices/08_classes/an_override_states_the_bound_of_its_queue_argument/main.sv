// @rejected:
//
// A method overriding a virtual one has arguments of matching types (LRM 8.20),
// and the standard does not say whether queues of two bounds match (LRM 6.22.1).
// Lyra takes them as equivalent types that do not match, in the front end it
// pins, since a formal argument passed by value holds its actual to its own
// bound (LRM 7.10.5), so an override of another bound would give the caller of
// the base method an answer the base method does not state.
module Top;
  virtual class Base;
    pure virtual function int kept(input int values [$:3]);
  endclass

  class Tight extends Base;
    virtual function int kept(input int values [$:1]);
      return values.size();
    endfunction
  endclass

  Tight tight;

  initial begin
    tight = new;
    $display("an override of another bound kept %0d", tight.kept('{1, 2, 3}));
  end
endmodule

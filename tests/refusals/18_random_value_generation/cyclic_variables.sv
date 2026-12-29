// A property, the elements of one, and a member of a structure (LRM 18.4), each
// in a unit of its own, since the first class of a unit refused ends the unit.
module Property;
  class Holder;
    randc bit [63:0] widest;
    randc bit [64:0] wider;  // refused: a 'randc' variable wider than 64 bits is not yet supported
    rand bit [64:0] drawn;
  endclass

  Holder holder = new;
  initial void'(holder.randomize());
endmodule

module Elements;
  class Holder;
    randc bit [63:0] widest[2];
    randc bit [64:0] wider[2];  // refused: a 'randc' variable wider than 64 bits is not yet supported
  endclass

  Holder holder = new;
  initial void'(holder.randomize());
endmodule

module Member;
  typedef struct {
    randc bit [63:0] widest;
    randc bit [64:0] wider;  // refused: a 'randc' variable wider than 64 bits is not yet supported
  } packet_t;
  class Holder;
    rand packet_t packet;
  endclass

  Holder holder = new;
  initial void'(holder.randomize());
endmodule

module Top;
  Property property_of ();
  Elements elements_of ();
  Member member_of ();
endmodule

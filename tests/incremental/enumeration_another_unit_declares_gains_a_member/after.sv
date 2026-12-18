// @remakes: $root p Top
//
// An enumeration a package declares gains a member, and nothing else changes.
// A module stepping through the enumeration's values reaches the new member
// (LRM 6.19.5.3), so the module's code means something else although its own
// text is untouched.

package p;
  typedef enum {A, B, C} e_t;
endpackage

module Top;
  p::e_t e = p::B;
  initial begin
    e = e.next();
    $display("%s", e.name());
  end
endmodule

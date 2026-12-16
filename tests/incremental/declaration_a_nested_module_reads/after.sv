// @remakes: $root Holder Inner
//
// A module's variable takes another type, so the module nested in it, which
// reads that variable by its plain name (LRM 23.4), reads it as the new type.
// The top states only that it holds an instance of the edited module, so it
// stays as it was; the design root states the new class.

module Holder;
  longint shared = 1;

  module Inner;
    longint seen;
    initial #1 seen = shared;
  endmodule
  Inner inner ();
endmodule

module Top;
  Holder holder ();
endmodule

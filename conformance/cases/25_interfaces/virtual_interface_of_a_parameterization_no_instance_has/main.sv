// A virtual interface's type is the interface together with its parameters,
// and a variable may be declared of a parameterization no instance has (LRM
// 25.9). Such a variable can hold nothing but null, so it compares equal to
// null and to another of its type left unassigned, while one of the
// parameterization an instance has reaches that instance: its members sized by
// the parameter, an interface it holds, a class it declares, and its
// subroutines. The interface here holds an instance, declares a class and a
// procedure, and sizes a member by its parameter, so every parameterization
// is one of its own.
interface Inner;
  int calls;

  function automatic void Count();
    calls = calls + 1;
  endfunction
endinterface

interface Bus #(
    parameter int W = 8
);
  logic [W-1:0] data;
  int started;
  Inner inner ();

  class Note;
    function int Width();
      return W;
    endfunction
  endclass

  initial started = 1;

  function automatic int Put(input logic [W-1:0] value);
    automatic Note n = new;
    data = value;
    inner.Count();
    return n.Width();
  endfunction
endinterface

class Holder;
  virtual Bus #(.W(4)) narrow;
  virtual Bus #(.W(12)) unbuilt;
  virtual Bus #(.W(12)) also_unbuilt;
endclass

module Top;
  Bus #(.W(4)) bus ();

  int width = 0;
  bit unbuilt_is_null = 1'b0;
  bit unbuilt_pair_equal = 1'b0;

  initial begin
    automatic Holder h = new;
    #1;
    h.narrow = bus;
    width = h.narrow.Put(4'hf);
    unbuilt_is_null = (h.unbuilt == null);
    unbuilt_pair_equal = (h.unbuilt == h.also_unbuilt);
  end

  final begin
    if (width !== 4) $fatal(1, "the class reported width %0d, expected 4", width);
    if (bus.data !== 4'hf) $fatal(1, "bus.data was %h, expected f", bus.data);
    if (bus.inner.calls !== 1) $fatal(1, "the held interface counted %0d calls, expected 1", bus.inner.calls);
    if (bus.started !== 1) $fatal(1, "the interface's procedure did not run");
    if (unbuilt_is_null !== 1'b1) $fatal(1, "a virtual interface no instance has was not null");
    if (unbuilt_pair_equal !== 1'b1) $fatal(1, "two unassigned virtual interfaces compared unequal");
    $display("All checks passed");
  end
endmodule

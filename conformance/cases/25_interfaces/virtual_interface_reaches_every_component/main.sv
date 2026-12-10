// Once a virtual interface holds an instance, every component of that instance
// is available through it (LRM 25.9): a variable, a name a modport defines by
// an expression -- storage it designates, or a value it computes (LRM 25.5.4)
// -- and an interface the instance itself instantiates, whose own components
// and subroutines are reached through it and which is itself a value a virtual
// interface of its type can hold. A component inside a generate block of the
// instance (LRM 27) or inside one of its named blocks (LRM 23.9) is reached
// through it the same way. The instance may be one named directly, one
// reached through an interface port, or one element of an array of instances.
// A virtual interface may be the result of a function and a member of a
// structure, and one whose parameters no instance has is a legal declaration
// that can only ever hold null.
//
// A parameter, a local parameter and an enumeration constant are components
// too, of the instance or of any scope inside it. The type of a virtual
// interface includes the parameters of its interface (LRM 25.9), so each of
// these reads the value that type fixes: two virtual interfaces of two
// specializations read two values of one name. They are read the same way
// through a view (LRM 25.10), through an element of an array of virtual
// interfaces, through a member of a structure or of a class, from inside a
// class method, and in a constraint (LRM 18.5).
interface Inner #(
    parameter int SP = 0
);
  logic [7:0] x;
  function automatic void Bump();
    x = x + 8'd1;
  endfunction
endinterface

typedef struct {
  int a;
  int b;
} Pair;

interface Bus #(
    parameter int    W     = 8,
    parameter string NAME  = "bus",
    parameter real   SCALE = 1.5,
    parameter Pair   PR    = '{a: 3, b: 4}
);
  localparam int DEPTH = W * 2;
  typedef enum logic [1:0] {
    IDLE,
    BUSY,
    DONE
  } state_t;

  logic [W-1:0] data;
  logic [3:0]   flags;
  Inner #(.SP(W + 1)) sub ();
  modport view(output .low(data[3:0]), input .plus(data + 8'd1), input flags);

  for (genvar i = 0; i < 2; i++) begin : lane
    localparam int LP = 20 + i;
    logic [7:0] y = 8'h10 + 8'(i);
  end

  if (W == 8) begin : ctrl
    localparam int GC = 5;
    typedef enum {
      RED,
      GREEN
    } color_t;
    logic [7:0] m;
    function automatic void Set();
      m = 8'h77;
    endfunction
  end

  initial begin : keep
    static logic [7:0] k = 8'h13;
  end
endinterface

module User (
    Bus b
);
  virtual Bus from_port;
  initial begin
    from_port = b;
    from_port.data = 8'h21;
  end
endmodule

typedef struct {
  virtual Bus bus;
  int         id;
} Binding;

class Holder;
  virtual Bus vif;
  rand int below_width;
  constraint within_width {below_width >= 0; below_width < vif.W;}
  function int Depth();
    return vif.DEPTH;
  endfunction
  function int Done();
    return int'(vif.DONE);
  endfunction
endclass

module Top;
  Bus one ();
  Bus many [2] ();
  Bus #(.W(16)) wide ();
  User u (one);

  virtual Bus held;
  virtual Bus.view viewed;
  virtual Bus #(.W(16)) wide_held;
  virtual Bus #(.W(32)) never_built;
  virtual Bus handles [2];
  virtual Inner #(.SP(9)) inner;
  Binding binding;
  Holder holder;

  logic [7:0] seen_plus = 8'h00;
  logic [3:0] seen_flags = 4'h0;
  logic [7:0] seen_lane = 8'h00;
  logic [7:0] seen_keep = 8'h00;
  bit never_built_is_null = 1'b0;

  function automatic virtual Bus Pick(int i);
    if (i == 0) return many[0];
    return many[1];
  endfunction

  // Fails the run when what a name read does not equal what its virtual
  // interface's type fixes.
  function automatic void Expect(int got, int want, string what);
    if (got != want) $fatal(1, "%s was %0d, expected %0d", what, got, want);
  endfunction

  initial begin
    #1;
    held = many[1];
    held.data = 8'h31;

    // A name the view defines over storage is written through the handle, and
    // one it computes is read through it.
    viewed = one;
    viewed.low = 4'h5;
    one.flags = 4'h9;
    seen_plus = viewed.plus;
    seen_flags = viewed.flags;

    held.sub.x = 8'h41;
    held = Pick(0);
    held.data = 8'h51;
    inner = held.sub;
    inner.x = 8'h71;
    held.sub.Bump();

    binding.bus = one;
    binding.id = 7;
    binding.bus.sub.x = 8'h61;

    held = many[1];
    seen_lane = held.lane[1].y;
    held.lane[0].y = 8'h81;
    held.ctrl.Set();
    seen_keep = held.keep.k;

    never_built_is_null = (never_built == null);

    // Constants of the instance and of the scopes inside it, each the value
    // the virtual interface's type fixes.
    Expect(held.W, 8, "held.W");
    Expect(held.DEPTH, 16, "held.DEPTH");
    Expect(int'(held.BUSY), 1, "held.BUSY");
    Expect(held.sub.SP, 9, "held.sub.SP");
    Expect(held.lane[1].LP, 21, "held.lane[1].LP");
    Expect(held.ctrl.GC, 5, "held.ctrl.GC");
    Expect(int'(held.ctrl.GREEN), 1, "held.ctrl.GREEN");
    Expect(held.PR.b, 4, "held.PR.b");
    if (held.NAME != "bus") $fatal(1, "held.NAME was %s, expected bus", held.NAME);
    if (held.SCALE != 1.5) $fatal(1, "held.SCALE was %f, expected 1.5", held.SCALE);

    // A second specialization reads its own values of the same names.
    wide_held = wide;
    Expect(wide_held.W, 16, "wide_held.W");
    Expect(wide_held.DEPTH, 32, "wide_held.DEPTH");
    Expect(wide_held.sub.SP, 17, "wide_held.sub.SP");
    Expect(int'(wide_held.DONE), 2, "wide_held.DONE");

    // The same names reached through every other way a virtual interface is
    // held.
    Expect(viewed.W, 8, "viewed.W");
    handles[1] = many[0];
    Expect(handles[1].DEPTH, 16, "handles[1].DEPTH");
    Expect(binding.bus.W, 8, "binding.bus.W");
    holder = new;
    holder.vif = one;
    Expect(holder.vif.sub.SP, 9, "holder.vif.sub.SP");
    Expect(holder.Depth(), 16, "holder.Depth()");
    Expect(holder.Done(), 2, "holder.Done()");
    repeat (8) begin
      Expect(holder.randomize(), 1, "holder.randomize()");
      Expect(int'(holder.below_width < 8), 1, "holder.below_width < 8");
    end
  end

  final begin
    // Written 21 through the port's handle, then its low nibble 5 through the
    // view.
    if (one.data !== 8'h25) $fatal(1, "one.data was %h, expected 25", one.data);
    if (seen_plus !== 8'h26) $fatal(1, "seen_plus was %h, expected 26", seen_plus);
    if (seen_flags !== 4'h9) $fatal(1, "seen_flags was %h, expected 9", seen_flags);
    if (many[1].data !== 8'h31) $fatal(1, "many[1].data was %h, expected 31", many[1].data);
    if (many[1].sub.x !== 8'h41) $fatal(1, "many[1].sub.x was %h, expected 41", many[1].sub.x);
    if (many[0].data !== 8'h51) $fatal(1, "many[0].data was %h, expected 51", many[0].data);
    // Written 71 through the nested instance held as a value, then bumped by
    // its own function called through the outer handle.
    if (many[0].sub.x !== 8'h72) $fatal(1, "many[0].sub.x was %h, expected 72", many[0].sub.x);
    if (one.sub.x !== 8'h61) $fatal(1, "one.sub.x was %h, expected 61", one.sub.x);
    if (seen_lane !== 8'h11) $fatal(1, "seen_lane was %h, expected 11", seen_lane);
    if (many[1].lane[0].y !== 8'h81)
      $fatal(1, "many[1].lane[0].y was %h, expected 81", many[1].lane[0].y);
    if (many[1].ctrl.m !== 8'h77)
      $fatal(1, "many[1].ctrl.m was %h, expected 77", many[1].ctrl.m);
    if (seen_keep !== 8'h13) $fatal(1, "seen_keep was %h, expected 13", seen_keep);
    if (never_built_is_null !== 1'b1) $fatal(1, "a virtual interface never assigned was not null");
    $display("All checks passed");
  end
endmodule

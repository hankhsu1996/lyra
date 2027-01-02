// A specialization of a parameterized class becomes a type of the program where
// its parameters are applied, in a typedef as much as in a call (LRM 8.25), and
// its static properties hold their declared initial values before any initial or
// always procedure starts (LRM 10.5), with no object of it needed (LRM 8.9). So
// each form below that only names a specialization has it initialized once,
// whatever is later evaluated. Each form names one of its own, told apart by
// `id`, over a class its module declares.
package P;
  int made[64];

  function automatic int Make(int id);
    made[id]++;
    return id;
  endfunction

  class Reg #(type T = int, int id = 0);
    static int r = Make(id);
    typedef int num;
    localparam int N = 3;
    T held;
  endclass

  // Names a specialization of its own over what it is given.
  class Deep #(type T = int, int id = 0);
    Reg #(T, id) inner;
  endclass

  // Never named, so no type of it exists.
  class Unnamed #(type T = int);
    static int r = Make(63);
  endclass
endpackage

module Top;
  class Local;
  endclass

  // Declarations.
  P::Reg #(Local, 1) variable;
  P::Reg #(Local, 2) array[3];
  P::Reg #(Local, 3) queue[$];
  typedef P::Reg #(Local, 4) Named;
  typedef struct {P::Reg #(Local, 5) a;} Record;
  localparam type Parameter = P::Reg #(Local, 6);

  // A constant or a type taken from the specialization.
  localparam int W = P::Reg #(Local, 7)::N;
  logic [P::Reg #(Local, 8)::N:0] vector;
  P::Reg #(Local, 9)::num number;

  // Subroutines, called or not.
  function void argument(P::Reg #(Local, 10) h);
  endfunction
  function P::Reg #(Local, 11) result();
    return null;
  endfunction
  function void unused();
    P::Reg #(Local, 12) h;
  endfunction

  // Procedures, run or not.
  initial begin
    automatic P::Reg #(Local, 13) h;
    if (0) begin
      automatic P::Reg #(Local, 14) never;
    end
    number = $bits(P::Reg #(Local, 15)::r);
  end

  // Generate constructs.
  if (1) begin : taken
    P::Reg #(Local, 16) h;
  end
  if (P::Reg #(Local, 17)::N == 3) begin : condition
  end
  for (genvar i = 0; i < 2; i++) begin : loop
    P::Reg #(Local, 18) h;
  end

  // A construct that is never evaluated in simulation (LRM 16.14.4).
  logic clk;
  restrict property (@(posedge clk) P::Reg #(Local, 19)::r == 1);

  // A class of the module.
  class Holder;
    P::Reg #(Local, 20) property_h;
    typedef P::Reg #(Local, 21) Inner;
    function void f();
      P::Reg #(Local, 22) h;
    endfunction
  endclass
  class Derived extends P::Reg #(Local, 23);
  endclass

  // Inside another specialization, as its argument and in its body.
  P::Reg #(P::Reg #(Local, 24), 25) nested;
  P::Deep #(Local, 26) through;
  P::Deep #(Local, 27) made_through = new;

  // A type holding the module's class, and the module's own generics.
  typedef struct {Local a;} HoldsLocal;
  P::Reg #(HoldsLocal, 28) of_struct;
  class Own #(int id = 29);
    static int r = P::Make(id);
  endclass
  Own #(30) own;
  Own #() own_default;

  initial begin
    for (int id = 1; id <= 30; id++) begin
      if (P::made[id] !== 1)
        $fatal(1, "form %0d was initialized %0d times, expected 1", id, P::made[id]);
    end
    if (P::made[63] !== 0) $fatal(1, "a class nothing names was initialized");
    $display("All checks passed");
  end
endmodule

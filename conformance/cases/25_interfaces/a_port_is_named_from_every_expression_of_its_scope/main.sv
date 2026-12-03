// A name through an interface port is a name of the scope that declares the
// port, so every expression that scope writes reaches it (LRM 25.3, 25.10). A
// process does, and reads a parameter of another instance by its hierarchical
// name as well (LRM 23.6). So does the initializer of a static variable of a
// procedure, a function or a task, which is evaluated before any process
// starts (LRM 6.8, 6.21), and so does what elaboration computes (LRM 3.12) --
// a parameter's default, which is evaluated in the declaring scope for every
// instance no instantiation assigns the parameter, whether or not another
// instance of the module does (LRM 6.20.1, 23.10), a local parameter's value,
// the value an instantiation assigns a child's parameter (LRM 23.10.2), and
// the condition, the case items and the loop of a generate construct (LRM
// 27.4, 27.5). Each instance reaches the instance its own port is bound to --
// one beside its module, one its parent binds to a port of its own, or one a
// hierarchical name reaches in another part of the design (LRM 23.3.3.4,
// 25.3) -- and an element of a port carrying a range is the element connected
// there. Two interfaces bound to each other each work out a local parameter
// from the other's parameter and a value of their own.
interface Bus #(parameter int N = 1);
  // The interface's own code reads N as well.
  int seen = -1;
  initial seen = N;

  class Shape;
    function int sides();
      return N;
    endfunction
  endclass
endinterface

module Leaf #(parameter int W = 0);
  int w = -1;
  initial w = W;
endmodule

module M(Bus p);
  parameter int K = p.N + 1;
  localparam int L = p.N * K;
  typedef p.Shape shape_t;

  int from_local = -1;
  initial from_local = L;

  int from_process = -1;
  int by_name = -1;
  initial begin
    from_process = p.N;
    by_name = Top.b2.N;
  end

  int from_initial = -1;
  int sides_made = -1;
  initial begin
    static int v = p.N * 10;
    static shape_t made = new;
    from_initial = v;
    sides_made = made.sides();
  end

  function automatic int from_function();
    static int s = p.N * 100;
    return s;
  endfunction

  int arm = -1;
  if (K + p.N > 10) begin : big
    initial arm = 1;
  end else begin : little
    initial arm = 2;
  end

  int item = -1;
  case (K + p.N)
    7: begin : seven
      initial item = 7;
    end
    12: begin : twelve
      initial item = 12;
    end
    default: begin : other
      initial item = 0;
    end
  endcase

  int blocks = 0;
  for (genvar i = 0; i < p.N; i++) begin : counted
    initial blocks++;
  end

  Leaf #(.W(p.N + 100)) leaf ();
endmodule

module R(Bus ps[2]);
  int from_task = -1;

  task automatic read_element(output int o);
    static int s = ps[1].N;
    o = s;
  endtask

  initial read_element(from_task);
endmodule

module Wrapper(Bus q);
  M inner (q);
endmodule

module Holder;
  Bus #(.N(11)) held ();
endmodule

interface Left #(parameter int Z = 1) (Right peer);
  localparam int V = peer.Y * Z;
  int seen = -1;
  initial seen = V;
endinterface

interface Right #(parameter int Y = 1) (Left peer);
  localparam int W = peer.Z + Y;
  int seen = -1;
  initial seen = W;
endinterface

module Top;
  Bus #(.N(3)) b1 ();
  Bus #(.N(5)) b2 ();
  Bus #(.N(7)) row_a[2] ();
  Bus #(.N(9)) row_b[2] ();
  M #(.K(9)) m (b1);
  M n (b1);
  M o (b2);
  R ra (row_a);
  R rb (row_b);
  Wrapper w (b2);
  Holder h ();
  if (1) begin : g
    M far (Top.h.held);
  end
  Left #(.Z(3)) left (Top.right);
  Right #(.Y(5)) right (left);

  initial begin
    #1;
    if (m.K !== 9) $fatal(1, "an assigned parameter takes the assigned value");
    if (n.K !== 4 || o.K !== 6)
      $fatal(1, "a default reads the instance its own port is bound to");
    if (m.from_initial !== 30 || n.from_initial !== 30 || o.from_initial !== 50)
      $fatal(1, "a static initializer of a procedure reads through the port");
    if (m.sides_made !== 3 || n.sides_made !== 3 || o.sides_made !== 5)
      $fatal(1, "a static initializer constructs the bound instance's class");
    if (m.from_function() !== 300 || n.from_function() !== 300
        || o.from_function() !== 500)
      $fatal(1, "a static initializer of a function reads through the port");
    if (ra.from_task !== 7 || rb.from_task !== 9)
      $fatal(1, "a static initializer of a task reads the connected element");
    if (m.arm !== 1 || n.arm !== 2 || o.arm !== 1)
      $fatal(1, "a generate condition reads through the port");
    if (m.item !== 12 || n.item !== 7 || o.item !== 0)
      $fatal(1, "a generate case expression reads through the port");
    if (m.from_local !== 27 || n.from_local !== 12 || o.from_local !== 30)
      $fatal(1, "a local parameter reads through the port");
    if (m.blocks !== 3 || n.blocks !== 3 || o.blocks !== 5)
      $fatal(1, "a generate loop's bound reads through the port");
    if (m.leaf.w !== 103 || n.leaf.w !== 103 || o.leaf.w !== 105)
      $fatal(1, "a value assigned to a child's parameter reads through the port");
    if (m.from_process !== 3 || o.from_process !== 5 || g.far.from_process !== 11)
      $fatal(1, "a process reads through the port");
    if (m.by_name !== 5 || g.far.by_name !== 5)
      $fatal(1, "a process reads another instance's parameter by its name");
    if (w.inner.K !== 6 || w.inner.blocks !== 5)
      $fatal(1, "a port bound to the parent's own port reads what that is bound to");
    if (g.far.K !== 12 || g.far.blocks !== 11)
      $fatal(1, "a port bound by a hierarchical name reads that instance");
    if (left.seen !== 15 || right.seen !== 8)
      $fatal(1, "two interfaces read each other's parameters through their ports");
    $display("All checks passed");
  end
endmodule

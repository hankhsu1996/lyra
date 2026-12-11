// A constraint may read an unpacked array that is a value and names no
// variable -- a parameter, or what a function returns -- wherever it may read
// a state variable's array, since a subexpression reading no random variable
// may be of any type (LRM 18.3). In a set it stands for every singular value
// under it, descending through a nested array (LRM 11.4.13), as a state
// variable's nested array does. An element of it may be read at a constant
// position, at the one a `foreach` binds, at one the call chooses (LRM 18.4),
// in a guard (LRM 18.5.12), as a distribution's item (LRM 18.5.3) and in a
// reduction's `with` clause at a position an element of a random array holds
// (LRM 18.5.7.2). A reduction of such an array whose `with` clause reads a
// random variable is an expression over that variable, and the index a `with`
// clause binds is a value, so a state array read at it may be keyed by any
// width (LRM 7.12.4). A function's result, and an element or a member of it,
// is a state value read after the random variables its argument is written
// with are chosen (LRM 18.5.11). The same holds of an inline constraint of
// `std::randomize` (LRM 18.12).
typedef enum logic [2:0] {RED, GREEN, BLUE, GRAY} hue_t;
localparam hue_t ALLOWED[2] = '{GREEN, GRAY};

package pal;
  localparam int PICKS[3] = '{3, 6, 10};
  localparam int GRID[2][3] = '{'{1, 2, 3}, '{4, 5, 6}};
endpackage

module Top;
  localparam int MOD_PICKS[4] = '{11, 12, 13, 14};

  typedef int three_t[3];
  typedef int queue_t[$];
  typedef int map_t[int];
  typedef struct {
    int low;
    int high;
  } span_t;

  // Each root in a set, and two of them mixed with other items.
  class Sets;
    localparam hue_t OWN[2] = '{RED, BLUE};
    rand hue_t h;
    rand hue_t g;
    rand int a;
    rand int b;
    rand int d;
    rand int e;
    rand int f;
    constraint unit_param { h inside {ALLOWED}; h != GREEN; }
    constraint class_param { g inside {OWN}; g != RED; }
    constraint package_param { a inside {pal::PICKS}; a != 3; a != 6; }
    constraint module_param { b inside {MOD_PICKS}; b > 13; }
    constraint mixed { d inside {0, pal::PICKS, [30:31]}; d > 6; d < 30; }
    constraint nested { e inside {pal::GRID}; e > 5; }
    constraint row { f inside {pal::GRID[1], MOD_PICKS[0]}; f < 5; }
  endclass

  // An element at a constant position, at a state variable's, and at one the
  // call chooses, of one and of two dimensions.
  class Positions;
    rand int a;
    rand int b;
    rand int c;
    rand bit [1:0] r;
    rand int col;
    rand bit [1:0] g;
    int at;
    constraint constant_position { a == pal::PICKS[1]; }
    constraint state_position { b == MOD_PICKS[at]; }
    constraint chosen {
      r < 3;
      c == pal::PICKS[r];
      c > 6;
    }
    constraint chosen_row {
      g < 2;
      col == pal::GRID[g][2];
      col > 3;
    }
    function new();
      at = 2;
    endfunction
  endclass

  // The position a `foreach` binds, over a variable and over the parameter.
  class Each;
    rand int v[3];
    rand int w[3];
    constraint over_variable { foreach (v[i]) v[i] == pal::PICKS[i] + 1; }
    constraint over_parameter {
      foreach (pal::PICKS[i]) w[i] == pal::PICKS[i] * 2;
    }
  endclass

  // A guard, a distribution, and reductions: one whose `with` clause reads
  // the parameter, one of the parameter whose clause reads a random variable,
  // and one whose clause reads a state array at the index it binds.
  class Forms;
    rand int x;
    rand int n;
    rand bit [1:0] idx[3];
    rand int y;
    constraint guarded {
      if (pal::PICKS[0] == 3) x == 1;
      else x == 2;
      if (pal::GRID[1][2] > 5) y == 7;
      else y == 8;
    }
    constraint distributed { n dist {pal::PICKS[0] := 1, pal::PICKS[2] := 1}; }
    constraint reduced {
      foreach (idx[i]) idx[i] < 3;
      idx.sum() with (pal::PICKS[item]) == 30;
    }
    rand int k;
    rand int t;
    constraint reduced_over_value {
      k inside {[0:9]};
      pal::PICKS.sum() with (item * k) == 38;
      t == twice(pal::PICKS.sum() with (item * k));
    }
    rand int m;
    int keyed[bit [99:0]];
    int weights[bit [99:0]];
    constraint weighted_by_key {
      m inside {[0:9]};
      keyed.sum() with (item * m + weights[item.index]) == 15;
    }
    function int twice(int v);
      return 2 * v;
    endfunction
    function new();
      keyed[1] = 1;
      keyed[2] = 2;
      weights[1] = 4;
      weights[2] = 5;
    endfunction
  endclass

  // What a function returns: a fixed-size array, a queue, an associative
  // array, and an array read after its argument is chosen.
  class Calls;
    rand int a;
    rand int b;
    rand int c;
    rand int d;
    rand bit [1:0] r;
    function three_t picks();
      return pal::PICKS;
    endfunction
    function queue_t pair();
      return '{7, 8};
    endfunction
    function map_t keyed();
      map_t m;
      m[5] = 40;
      m[9] = 41;
      return m;
    endfunction
    function three_t shifted(bit [1:0] k);
      three_t t;
      foreach (t[i]) t[i] = pal::PICKS[i] + k;
      return t;
    endfunction
    constraint fixed_size { a inside {picks()}; a > 6; }
    constraint queue { b inside {pair()}; b > 7; }
    constraint associative { c inside {keyed()}; c != 40; }
    constraint after_argument {
      r == 2;
      d inside {shifted(r)};
      d > 10;
    }
    rand int e;
    rand int f;
    function span_t span_of(bit [1:0] k);
      span_t s;
      s.low = k * 10;
      s.high = k * 10 + 5;
      return s;
    endfunction
    constraint member_after_argument {
      f == shifted(r)[0];
      e == span_of(r).high;
    }
  endclass

  // A state variable's nested array in a set.
  class StateGrid;
    int grid[2][2];
    rand int n;
    constraint c { n inside {grid}; n > 3; }
    function new();
      grid = '{'{1, 2}, '{3, 4}};
    endfunction
  endclass

  int answered;

  initial begin
    Sets sets;
    Positions positions;
    Each each;
    Forms forms;
    Calls calls;
    StateGrid state_grid;
    int s;
    sets = new;
    positions = new;
    each = new;
    forms = new;
    calls = new;
    state_grid = new;

    for (int n = 0; n < 10; n++) begin
      answered = sets.randomize();
      if (answered !== 1) $fatal(1, "a set's call answered %0d", answered);
      if (sets.h !== GRAY) $fatal(1, "a $unit parameter's set gave %s", sets.h.name());
      if (sets.g !== BLUE) $fatal(1, "a class parameter's set gave %s", sets.g.name());
      if (sets.a !== 10) $fatal(1, "a package parameter's set gave %0d", sets.a);
      if (sets.b !== 14) $fatal(1, "a module parameter's set gave %0d", sets.b);
      if (sets.d !== 10) $fatal(1, "a mixed set gave %0d", sets.d);
      if (sets.e !== 6) $fatal(1, "a nested parameter's set gave %0d", sets.e);
      if (sets.f !== 4) $fatal(1, "a row of a parameter gave %0d", sets.f);

      answered = positions.randomize();
      if (answered !== 1) $fatal(1, "a position's call answered %0d", answered);
      if (positions.a !== 6) $fatal(1, "PICKS[1] read as %0d", positions.a);
      if (positions.b !== 13) $fatal(1, "MOD_PICKS[at] read as %0d", positions.b);
      if (positions.r !== 2 || positions.c !== 10)
        $fatal(1, "PICKS[%0d] read as %0d", positions.r, positions.c);
      if (positions.g !== 1 || positions.col !== 6)
        $fatal(1, "GRID[%0d][2] read as %0d", positions.g, positions.col);

      answered = each.randomize();
      if (answered !== 1) $fatal(1, "a foreach's call answered %0d", answered);
      foreach (each.v[i])
        if (each.v[i] !== pal::PICKS[i] + 1)
          $fatal(1, "v[%0d] holds %0d", i, each.v[i]);
      foreach (each.w[i])
        if (each.w[i] !== pal::PICKS[i] * 2)
          $fatal(1, "w[%0d] holds %0d", i, each.w[i]);

      answered = forms.randomize();
      if (answered !== 1) $fatal(1, "a form's call answered %0d", answered);
      if (forms.x !== 1) $fatal(1, "a guard on PICKS[0] chose %0d", forms.x);
      if (forms.y !== 7) $fatal(1, "a guard on GRID[1][2] chose %0d", forms.y);
      if (forms.n !== 3 && forms.n !== 10)
        $fatal(1, "a distribution over PICKS gave %0d", forms.n);
      foreach (forms.idx[i])
        if (forms.idx[i] !== 2) $fatal(1, "idx[%0d] holds %0d", i, forms.idx[i]);
      if (forms.k !== 2) $fatal(1, "PICKS.sum() with (item * k) chose k %0d", forms.k);
      if (forms.t !== 76) $fatal(1, "a reduction as an argument gave %0d", forms.t);
      if (forms.m !== 2) $fatal(1, "a sum weighted by key chose m %0d", forms.m);

      answered = calls.randomize();
      if (answered !== 1) $fatal(1, "a call's call answered %0d", answered);
      if (calls.a !== 10) $fatal(1, "a fixed-size result gave %0d", calls.a);
      if (calls.b !== 8) $fatal(1, "a queue result gave %0d", calls.b);
      if (calls.c !== 41) $fatal(1, "an associative result gave %0d", calls.c);
      if (calls.r !== 2 || calls.d !== 12)
        $fatal(1, "shifted(%0d) gave %0d", calls.r, calls.d);
      if (calls.e !== 25) $fatal(1, "span_of(%0d).high gave %0d", calls.r, calls.e);
      if (calls.f !== 5) $fatal(1, "shifted(%0d)[0] gave %0d", calls.r, calls.f);

      answered = state_grid.randomize();
      if (answered !== 1) $fatal(1, "a state grid's call answered %0d", answered);
      if (state_grid.n !== 4) $fatal(1, "a state grid's set gave %0d", state_grid.n);

      s = 0;
      answered = std::randomize(s) with { s inside {pal::PICKS}; s > 6; };
      if (answered !== 1) $fatal(1, "std::randomize answered %0d", answered);
      if (s !== 10) $fatal(1, "std::randomize over PICKS gave %0d", s);
    end
    $display("All checks passed");
  end
endmodule

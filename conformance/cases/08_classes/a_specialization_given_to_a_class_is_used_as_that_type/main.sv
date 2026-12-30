// The argument a type parameter is given may itself be a specialization, which
// is a type with static properties of its own (LRM 8.25). The class given it
// uses that type wherever it names its parameter: it constructs one (LRM 8.7),
// calls its static methods, a task among them, reads, writes, randomizes and
// waits on its static properties, casts toward it (LRM 8.16), extends it with
// its constructor's own defaults (LRM 8.7, 8.17), holds it in a queue and a
// structure, and puts it in a mailbox of no type, from which only that type is
// taken (LRM 15.4). One class given a specialization and given a class that is
// none does the same with each, and one specialization may extend another of
// the same class (LRM 8.13). A static constraint is turned off for one
// specialization alone (LRM 18.5.10).
package lib;
  class Item;
  endclass

  class Plain extends Item;
    static int count = 5;
    int id;

    function new(int id = 1);
      this.id = id;
    endfunction

    static function int scaled(int x, logic [99:0] wide = 7);
      return x + int'(wide);
    endfunction

    static function logic [99:0] widened(int x);
      return {68'h1, x};
    endfunction

    static task later(output int o);
      #1 o = 100;
    endtask

    virtual function string kind();
      return "plain";
    endfunction
  endclass

  class Sized #(int N = 3) extends Item;
    static int count = N * 10;
    int id;

    function new(int id = N * 2);
      this.id = id;
    endfunction

    static function int scaled(int x, logic [99:0] wide = N);
      return N * x + int'(wide);
    endfunction

    static function logic [99:0] widened(int x);
      return {68'(N), x};
    endfunction

    static task later(output int o);
      #(N) o = N * 100;
    endtask

    virtual function string kind();
      return $sformatf("sized%0d", N);
    endfunction
  endclass

  class User #(type T = Plain);
    typedef struct {T held; int n;} entry_t;

    static T last;
    T queue[$];
    entry_t entry;
    rand bit [7:0] value;
    static constraint small_c {value < 10;}

    function T make();
      T made = new;
      queue.push_back(made);
      last = made;
      entry.held = made;
      entry.n = queue.size();
      return made;
    endfunction

    function int ids();
      ids = 0;
      foreach (queue[i]) ids += queue[i].id;
    endfunction

    static function bit accepts(Item item);
      T t;
      return $cast(t, item);
    endfunction

    static function int bump(int by);
      T::count += by;
      return T::count;
    endfunction

    static function bit chosen();
      bit found = std::randomize(T::count) with {T::count inside {[60 : 70]};};
      return found && T::count inside {[60 : 70]};
    endfunction

    static function int scaled(int x);
      return T::scaled(x) * 1000 + T::scaled(x, 2);
    endfunction

    static function logic [99:0] widened(int x);
      return T::widened(x);
    endfunction

    static task later(output int o);
      T::later(o);
    endtask

    static task reaches(int wanted, output bit seen);
      wait (T::count == wanted) seen = 1;
    endtask

    static task put(mailbox box);
      box.put(last);
    endtask

    static function bit takes(mailbox box);
      T t;
      return box.try_get(t) == 1 && t == last;
    endfunction
  endclass

  class Extending #(type T = Plain) extends T;
    function new(int id = 40);
      super.new(id + 2);
    endfunction

    virtual function string kind();
      return {"extending ", super.kind()};
    endfunction
  endclass

  class Defaulted #(type T = Plain) extends T;
  endclass

  class Level #(int N = 0) extends Plain;
    static int uses = 0;

    static function int use_it();
      uses += N + 1;
      return uses;
    endfunction
  endclass

  // Given one of its own specializations, one specialization extends another.
  class Over #(type T = Level #(0)) extends T;
    static int uses = 100;

    static function int both();
      uses += 1;
      return uses * 100 + T::use_it();
    endfunction
  endclass
endpackage

module Top;
  import lib::*;

  typedef User #(Plain) UsesPlain;
  typedef User #(Sized #(3)) UsesThree;
  typedef User #(Sized #(4)) UsesFour;

  UsesPlain plain;
  UsesThree three;
  UsesFour four;
  int watched;
  always_comb watched = Sized #(3)::count * 1000 + Sized #(4)::count;

  initial begin
    automatic Plain p;
    automatic Sized #(3) s3;
    automatic Sized #(4) s4;
    automatic Extending #(Plain) over_plain = new;
    automatic Extending #(Sized #(4)) over_four = new;
    automatic Defaulted #(Sized #(3)) defaulted = new;
    automatic mailbox box = new;
    automatic int a, b, c;
    automatic bit seen_three = 0, seen_four = 0;

    plain = new;
    three = new;
    four = new;
    p = plain.make();
    s3 = three.make();
    void'(four.make());
    s4 = four.make();
    if (p.kind() != "plain" || s3.kind() != "sized3" || s4.kind() != "sized4")
      $fatal(1, "made %s, %s and %s", p.kind(), s3.kind(), s4.kind());
    if (plain.ids() !== 1 || three.ids() !== 6 || four.ids() !== 16)
      $fatal(1, "ids were %0d, %0d and %0d, expected 1, 6 and 16",
             plain.ids(), three.ids(), four.ids());
    if (four.entry.n !== 2 || four.entry.held != s4 || UsesThree::last != s3)
      $fatal(1, "each keeps what it made");

    if ({UsesPlain::accepts(p), UsesPlain::accepts(s3), UsesPlain::accepts(s4),
         UsesThree::accepts(p), UsesThree::accepts(s3), UsesThree::accepts(s4),
         UsesFour::accepts(p), UsesFour::accepts(s3), UsesFour::accepts(s4)}
        !== 9'b100_010_001)
      $fatal(1, "a class accepts an object of its own argument alone");
    if (over_plain.kind() != "extending plain" || over_plain.id !== 42)
      $fatal(1, "extending a class gave %s %0d", over_plain.kind(),
             over_plain.id);
    if (over_four.kind() != "extending sized4" || over_four.id !== 42)
      $fatal(1, "extending a specialization gave %s %0d", over_four.kind(),
             over_four.id);
    if (defaulted.kind() != "sized3" || defaulted.id !== 6)
      $fatal(1, "a constructor left out gave %s %0d", defaulted.kind(),
             defaulted.id);

    if (UsesPlain::scaled(5) !== 12007 || UsesThree::scaled(5) !== 18017 ||
        UsesFour::scaled(5) !== 24022)
      $fatal(1, "scaled to %0d, %0d and %0d", UsesPlain::scaled(5),
             UsesThree::scaled(5), UsesFour::scaled(5));
    if (UsesPlain::widened(9) !== {68'h1, 32'd9} ||
        UsesFour::widened(9) !== {68'h4, 32'd9})
      $fatal(1, "widened to %h and %h", UsesPlain::widened(9),
             UsesFour::widened(9));
    UsesPlain::later(a);
    UsesThree::later(b);
    UsesFour::later(c);
    if (a !== 100 || b !== 300 || c !== 400 || $time !== 8)
      $fatal(1, "tasks gave %0d, %0d and %0d at %0t", a, b, c, $time);

    fork
      UsesThree::reaches(31, seen_three);
      UsesFour::reaches(41, seen_four);
    join_none
    #1;
    if (UsesPlain::bump(2) !== 7 || UsesThree::bump(1) !== 31)
      $fatal(1, "each writes its own argument's static property");
    #1;
    if (Plain::count !== 7 || Sized #(3)::count !== 31 ||
        Sized #(4)::count !== 40)
      $fatal(1, "counts were %0d, %0d and %0d, expected 7, 31 and 40",
             Plain::count, Sized #(3)::count, Sized #(4)::count);
    if (seen_three !== 1 || seen_four !== 0)
      $fatal(1, "a wait on one's static property is woken by that one");
    if (watched !== 31040) $fatal(1, "watched %0d, expected 31040", watched);
    void'(UsesFour::bump(1));
    #1;
    if (seen_four !== 1 || watched !== 31041)
      $fatal(1, "the other's wait ended %b, watched %0d", seen_four, watched);
    if (!UsesPlain::chosen() || !UsesFour::chosen() || Sized #(3)::count !== 31)
      $fatal(1, "each randomizes its own argument's static property");

    UsesThree::put(box);
    UsesFour::put(box);
    if (UsesFour::takes(box)) $fatal(1, "took a handle of another type");
    if (!UsesThree::takes(box) || !UsesFour::takes(box))
      $fatal(1, "a handle is taken as the type it was put as");

    three.small_c.constraint_mode(0);
    if (three.small_c.constraint_mode() !== 0 ||
        plain.small_c.constraint_mode() !== 1 ||
        four.small_c.constraint_mode() !== 1)
      $fatal(1, "a static constraint is one specialization's");
    if (three.randomize() with {value == 200;} !== 1 ||
        four.randomize() with {value == 200;} !== 0)
      $fatal(1, "only the one turned off allows 200");

    if (Over #(Level #(1))::both() !== 10102 ||
        Over #(Over #(Level #(1)))::T::both() !== 10204)
      $fatal(1, "one specialization extends another");
    if (Level #(1)::uses !== 4 || Level #(0)::uses !== 0)
      $fatal(1, "uses were %0d and %0d, expected 4 and 0", Level #(1)::uses,
             Level #(0)::uses);
    $display("All checks passed");
  end
endmodule

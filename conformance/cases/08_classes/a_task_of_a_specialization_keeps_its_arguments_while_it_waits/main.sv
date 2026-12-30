// An argument passed by value is a copy the subroutine owns (LRM 13.5.1), so a
// task that waits still holds what it was given after the caller's variable
// has changed, and what the task writes to its formal never reaches that
// variable. That holds for a task of a class specialization (LRM 8.25) however
// it is entered: through an object, through a handle of its base as a virtual
// method (LRM 8.20), through `super` (LRM 8.15), as a class with no parameters
// inherits it (LRM 8.13), and as a static method (LRM 8.10). Each execution
// counts in the static property of the specialization declaring the task (LRM
// 8.9), copies its outputs when it returns (LRM 13.5.2), and may be started by
// a fork and ended by `disable fork` (LRM 9.3.2, 9.6.3).
package lib;
  class Item;
    int id;
    function new(int id);
      this.id = id;
    endfunction
  endclass

  virtual class Worker #(type T = int);
    pure virtual task work(string name, T item, int parts[$], output string seen);
  endclass

  class Slow #(type T = int, int N = 1) extends Worker #(T);
    static int begun = 0;
    static int ended = 0;

    virtual task work(string name, T item, int parts[$], output string seen);
      begun++;
      name = {name, "!"};
      #2;
      parts.push_back(N);
      seen = $sformatf("%s %0d %0d", name, item.id, parts.sum());
      ended++;
    endtask

    static task shared(string name, output string seen);
      begun++;
      #2 seen = {name, "?"};
      ended++;
    endtask
  endclass

  class Twice #(int N = 1) extends Slow #(Item, N);
    virtual task work(string name, Item item, int parts[$], output string seen);
      string first;
      super.work(name, item, parts, first);
      super.work({name, "again"}, item, parts, seen);
      seen = {first, "/", seen};
    endtask
  endclass

  class Inherits extends Slow #(Item, 100);
  endclass
endpackage

module Top;
  import lib::*;

  string name, seen;
  Item item;
  int parts[$];

  // What the caller passes, changed while the task it called is waiting.
  task automatic give();
    name = "one";
    item = new(7);
    parts = '{10, 20};
    seen = "unset";
    fork
      #1 begin
        name = "changed";
        item = new(8);
        parts = '{};
      end
    join_none
  endtask

  // The caller's variables are as the other process left them.
  task automatic expect_seen(string expected, string how);
    if (seen !== expected)
      $fatal(1, "%s: seen was \"%s\", expected \"%s\"", how, seen, expected);
    if (name !== "changed" || item.id !== 8 || parts.size() !== 0)
      $fatal(1, "%s: a variable of the caller was written", how);
  endtask

  initial begin
    automatic Slow #(Item, 1) direct = new;
    automatic Slow #(Item, 2) other = new;
    automatic Twice #(1) twice = new;
    automatic Inherits inherits = new;
    automatic Worker #(Item) base;

    give();
    direct.work(name, item, parts, seen);
    expect_seen("one! 7 31", "through an object");
    if (Slow #(Item, 1)::ended !== 1 || Slow #(Item, 2)::begun !== 0)
      $fatal(1, "the call counted in another specialization");

    give();
    base = other;
    base.work(name, item, parts, seen);
    expect_seen("one! 7 32", "through a handle of its base");
    if (Slow #(Item, 1)::ended !== 1 || Slow #(Item, 2)::ended !== 1)
      $fatal(1, "the virtual call counted in another specialization");

    give();
    base = twice;
    base.work(name, item, parts, seen);
    expect_seen("one! 7 31/oneagain! 7 31", "through super");
    if (Slow #(Item, 1)::ended !== 3)
      $fatal(1, "each call through super counts where the task is declared");

    give();
    inherits.work(name, item, parts, seen);
    expect_seen("one! 7 130", "inherited");
    if (Slow #(Item, 100)::ended !== 1 || Inherits::ended !== 1)
      $fatal(1, "an inherited task counts where it is declared");

    give();
    Slow #(Item, 2)::shared(name, seen);
    expect_seen("one?", "as a static method");
    if (Slow #(Item, 2)::ended !== 2)
      $fatal(1, "a static task counts in its specialization");

    begin
      automatic string left = "unset", right = "unset";
      give();
      fork
        direct.work(name, item, parts, left);
        base.work(name, item, parts, right);
        other.work(name, item, parts, seen);
      join
      expect_seen("one! 7 32", "in a fork");
      if (left !== "one! 7 31" || right !== "one! 7 31/oneagain! 7 31")
        $fatal(1, "forked calls saw \"%s\" and \"%s\"", left, right);
      if (Slow #(Item, 1)::ended !== 6 || Slow #(Item, 2)::ended !== 3)
        $fatal(1, "forked calls ended %0d and %0d times",
               Slow #(Item, 1)::ended, Slow #(Item, 2)::ended);
    end

    fork
      begin
        give();
        fork
          direct.work(name, item, parts, seen);
          Slow #(Item, 1)::shared(name, seen);
        join_none
        #1 disable fork;
      end
    join
    #3;
    if (seen !== "unset" || Slow #(Item, 1)::begun !== 8 ||
        Slow #(Item, 1)::ended !== 6)
      $fatal(1, "a disabled call went on: \"%s\", begun %0d, ended %0d", seen,
             Slow #(Item, 1)::begun, Slow #(Item, 1)::ended);
    $display("All checks passed");
  end
endmodule

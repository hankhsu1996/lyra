// `new` followed by a handle makes a shallow copy (LRM 8.12): a new object
// whose every property holds what the copied object's held. A handle is
// copied, so both objects name the same object through it; a value is copied,
// so a string, an aggregate or a container the copy holds is its own, and
// writing it leaves the copied object as it was. A `local`, `protected` or
// `const` property is copied as any other. A copy of a weak reference (LRM
// 8.30) names its referent without keeping it, as the copied one does.
//
// The copy is a different object (LRM 8.12), so a wait on a property of the
// copied object is not woken by a write to the copy.
interface Bus;
  logic [3:0] data;
endinterface

class Inner;
  int j = 5;
endclass

typedef struct packed {
  logic [3:0] hi;
  bit [3:0] lo;
} packed_t;

typedef struct {
  string name;
  int count;
} named_t;

typedef enum {RED, GREEN, BLUE} color_t;

typedef int three_t[3];
typedef int dynamic_t[];
typedef int queue_t[$];

class Held;
  bit [7:0] two_state;
  logic [7:0] four_state;
  logic [199:0] wide;
  real r;
  color_t color;
  packed_t packed_value;
  string s;
  named_t named;
  three_t fixed;
  dynamic_t dynamic;
  queue_t queue;
  int by_key[string];
  Inner inner;
  Inner none;
  virtual Bus bus;
  chandle c;
  local int hidden;
  protected int guarded;
  const int fixed_at_construction;

  function new(int seed);
    fixed_at_construction = seed;
    hidden = seed + 1;
    guarded = seed + 2;
  endfunction

  function int hidden_value();
    return hidden;
  endfunction

  function int guarded_value();
    return guarded;
  endfunction

  function void set_hidden(int value);
    hidden = value;
  endfunction
endclass

module Top;
  typedef std::weak_reference #(Inner) inner_ref;

  Bus bus_instance();

  int checks_done;

  initial begin
    automatic Held a = new(10);
    automatic Held b;

    a.two_state = 8'hA5;
    a.four_state = 8'b1x0z_1010;
    a.wide = {8'hC3, 184'b0, 8'h3C};
    a.r = 2.5;
    a.color = BLUE;
    a.packed_value = packed_t'{hi: 4'bx01z, lo: 4'h6};
    a.s = "source";
    a.named = '{name: "named", count: 3};
    a.fixed = '{1, 2, 3};
    a.dynamic = '{4, 5};
    a.queue = '{6, 7, 8};
    a.by_key["k"] = 9;
    a.inner = new;
    a.bus = bus_instance;

    b = new a;

    if (b === a) $fatal(1, "a copy is the object it copied");
    if (b.two_state !== 8'hA5) $fatal(1, "a 2-state property copied as %h", b.two_state);
    if (b.four_state !== 8'b1x0z_1010)
      $fatal(1, "a 4-state property copied as %b", b.four_state);
    if (b.wide !== {8'hC3, 184'b0, 8'h3C}) $fatal(1, "a wide property copied as %h", b.wide);
    if (b.r != 2.5) $fatal(1, "a real property copied as %f", b.r);
    if (b.color != BLUE) $fatal(1, "an enum property copied as %s", b.color.name());
    if (b.packed_value !== packed_t'{hi: 4'bx01z, lo: 4'h6})
      $fatal(1, "a packed structure copied as %b", b.packed_value);
    if (b.s != "source") $fatal(1, "a string copied as \"%s\"", b.s);
    if (b.named.name != "named" || b.named.count != 3)
      $fatal(1, "an unpacked structure copied as %p", b.named);
    if (b.fixed != three_t'{1, 2, 3}) $fatal(1, "a fixed array copied as %p", b.fixed);
    if (b.dynamic != dynamic_t'{4, 5}) $fatal(1, "a dynamic array copied as %p", b.dynamic);
    if (b.queue != queue_t'{6, 7, 8}) $fatal(1, "a queue copied as %p", b.queue);
    if (b.by_key.num() != 1 || b.by_key["k"] != 9)
      $fatal(1, "an associative array copied as %p", b.by_key);
    if (b.inner !== a.inner) $fatal(1, "a handle copied names another object");
    if (b.none !== null) $fatal(1, "a null handle copied names an object");
    if (b.bus != a.bus) $fatal(1, "a virtual interface copied names another instance");
    if (b.c != a.c) $fatal(1, "a chandle was not copied");
    if (b.hidden_value() != 11) $fatal(1, "a local property copied as %0d", b.hidden_value());
    if (b.guarded_value() != 12)
      $fatal(1, "a protected property copied as %0d", b.guarded_value());
    if (b.fixed_at_construction != 10)
      $fatal(1, "a const property copied as %0d", b.fixed_at_construction);

    // The copy's values are its own.
    b.s = "copy";
    b.named.name = "renamed";
    b.fixed[0] = 100;
    b.dynamic[0] = 100;
    b.queue.push_back(100);
    b.by_key["other"] = 100;
    b.set_hidden(100);
    b.wide = '0;
    if (a.s != "source") $fatal(1, "writing the copy's string wrote the source's");
    if (a.named.name != "named") $fatal(1, "writing the copy's structure wrote the source's");
    if (a.fixed[0] != 1) $fatal(1, "writing the copy's fixed array wrote the source's");
    if (a.dynamic[0] != 4) $fatal(1, "writing the copy's dynamic array wrote the source's");
    if (a.queue.size() != 3) $fatal(1, "writing the copy's queue wrote the source's");
    if (a.by_key.num() != 1) $fatal(1, "writing the copy's associative array wrote the source's");
    if (a.hidden_value() != 11) $fatal(1, "writing the copy's local property wrote the source's");
    if (a.wide !== {8'hC3, 184'b0, 8'h3C})
      $fatal(1, "writing the copy's wide value wrote the source's");

    // The object both handles name is one object (LRM 8.12).
    b.inner.j = 50;
    if (a.inner.j != 50) $fatal(1, "a copied handle names a copy of its object");
    checks_done++;
  end

  // A wait on the copied object's property is not woken by the copy.
  initial begin
    automatic Held a = new(0);
    automatic Held b;
    automatic bit woken;
    a.two_state = 1;
    b = new a;
    fork
      begin
        @(a.two_state);
        woken = 1;
      end
    join_none
    #1;
    b.two_state = 2;
    #1;
    if (woken) $fatal(1, "a write to the copy woke a wait on the copied object");
    a.two_state = 3;
    #1;
    if (!woken) $fatal(1, "a write to the copied object did not wake its wait");
    checks_done++;
  end

  // A copy of a weak reference does not keep its referent either.
  initial begin
    automatic Inner kept = new;
    automatic inner_ref w = new(kept);
    automatic inner_ref copied;
    copied = new w;
    if (copied === w) $fatal(1, "a copied weak reference is the one it copied");
    if (copied.get() !== kept) $fatal(1, "a copied weak reference answers another referent");
    w.clear();
    if (copied.get() !== kept) $fatal(1, "clearing a weak reference cleared its copy");
    kept = null;
    wait (copied.get() == null);
    checks_done++;
  end

  final begin
    if (checks_done !== 3) $fatal(1, "%0d of 3 groups of checks ran", checks_done);
    $display("All checks passed");
  end
endmodule

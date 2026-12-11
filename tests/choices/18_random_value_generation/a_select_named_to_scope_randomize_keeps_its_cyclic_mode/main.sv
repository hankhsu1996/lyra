// The scope randomize function is handed a list of variable identifiers (LRM
// 18.12), and the front end Lyra pins accepts a select of one as an extension.
// A call naming a variable does not change it from cyclic to noncyclic (LRM
// 18.11), and Lyra reads a select the same way: it names a part of the variable
// its place lies in -- the property a handle leads to, where it goes through
// one -- and that part keeps the cyclic mode it is declared with. A member of
// an unpacked structure is declared by its own qualifier (LRM 18.4), and a bit,
// or a member of a packed structure, which is treated as an integral value,
// names bits of the part around it. So each of these runs
// through its values before any repeats: a member of a structure, the same
// bit of a packed member reached by an index and by the packed member's name,
// and a property reached through two handles.
module Top;
  typedef struct packed {
    bit [1:0] hi;
    bit [1:0] lo;
  } pair_t;

  typedef struct {
    randc bit [1:0] c;
    randc pair_t p;
  } held_t;

  class Leaf;
    randc bit [1:0] c;
  endclass

  class Holder;
    Leaf leaf;
    function new();
      leaf = new;
    endfunction
  endclass

  held_t loose;
  held_t by_index;
  held_t by_member;
  Holder holder;

  initial begin
    bit [3:0] seen;
    bit first;
    int repeated;

    seen = 0;
    repeat (4) begin
      void'(std::randomize(loose.c));
      seen[loose.c] = 1;
    end
    if (seen !== 4'b1111) $fatal(1, "a member named by its select repeated a value");

    repeated = 0;
    repeat (20) begin
      void'(std::randomize(by_index.p[2]));
      first = by_index.p[2];
      void'(std::randomize(by_index.p[2]));
      if (by_index.p[2] == first) repeated++;
    end
    if (repeated !== 0)
      $fatal(1, "%0d pairs of a bit named by an index repeated it", repeated);

    repeated = 0;
    repeat (20) begin
      void'(std::randomize(by_member.p.hi[0]));
      first = by_member.p.hi[0];
      void'(std::randomize(by_member.p.hi[0]));
      if (by_member.p.hi[0] == first) repeated++;
    end
    if (repeated !== 0)
      $fatal(1, "%0d pairs of a bit named through a packed member repeated it", repeated);

    holder = new;
    seen = 0;
    repeat (4) begin
      void'(std::randomize(holder.leaf.c));
      seen[holder.leaf.c] = 1;
    end
    if (seen !== 4'b1111) $fatal(1, "a property reached through handles repeated a value");

    $display("All checks passed");
  end
endmodule

// A constraint reads the state variables it names as their current values (LRM
// 18.5), and reading an element an array does not hold gives the value Table
// 7-1 gives, or an associative array's own default (LRM 7.4.5, 7.8.6, 7.9.11),
// while only a write or a reference argument adds an entry (LRM 7.8.7). So a
// constraint reading such an element leaves the array as it was, whether the
// index is a constant, a state variable, a string, or a random variable the
// call does not choose (LRM 18.8), whether the array is keyed by a type or by
// any integral value (LRM 7.8.1), whether the element is an operand, a
// function's argument (LRM 18.5.11), a soft constraint's (LRM 18.5.13) or an
// array a `foreach` iterates (LRM 18.5.7), and an element the array does hold
// reads as it is.
module Top;
  typedef struct {
    int one;
    int listed[];
  } Listed;

  class Reader;
    int by_number[int];
    int with_default[int];
    int by_name[string];
    int queued[$];
    int sized[];
    int wild[*];
    int rows[int][];
    int rows_with_default[int][];
    int fixed_rows[int][2];
    int wild_rows[*][];
    int named_rows[string][];
    int keyed_rows[int][int];
    int planes[int][int][];
    int stacks[int][][];
    Listed records[int];
    static int shared_rows[int][];
    int at = 7;
    string name = "absent";
    rand int held_at;
    rand int from_number;
    rand int from_default;
    rand int from_name;
    rand int from_queue;
    rand int from_sized;
    rand int from_wild;
    rand int from_held;
    rand int from_call;
    rand int from_soft;
    rand int present;
    rand int picked;
    rand int beside_row;
    rand int beside_default_row;
    rand int beside_fixed_row;
    rand int beside_held_row;
    function int twice(int v);
      return 2 * v;
    endfunction
    constraint reads {
      from_number == by_number[3];
      from_default == with_default[at];
      from_name == by_name[name];
      from_queue == queued[at];
      from_sized == sized[at];
      from_wild == wild[2] + wild[3];
      from_held == by_number[held_at];
      from_call == twice(with_default[9]) + twice(by_number[4]);
      soft from_soft == by_number[5] + queued[at];
      present == by_number[1] + queued[1] + sized[0];
    }
    // A row not held has no element, or those of the row the default gives, or
    // the elements of its declaration, each the element type's default.
    constraint iterates {
      beside_row == 1;
      foreach (rows[3][j]) beside_row == 2;
      foreach (rows[at][j]) beside_row == 2;
      foreach (wild_rows[3][j]) beside_row == 2;
      foreach (named_rows[name][j]) beside_row == 2;
      foreach (keyed_rows[3][j]) beside_row == 2;
      foreach (planes[3][4][j]) beside_row == 2;
      foreach (planes[1][4][j]) beside_row == 2;
      foreach (planes[3][picked][j]) beside_row == 2;
      foreach (stacks[3][picked][j]) beside_row == 2;
      foreach (records[3].listed[j]) beside_row == 2;
      foreach (shared_rows[3][j]) beside_row == 2;
      beside_default_row inside {[4:6]};
      foreach (rows_with_default[3][j])
        beside_default_row != rows_with_default[3][j];
      beside_fixed_row inside {[0:1]};
      foreach (fixed_rows[3][j]) beside_fixed_row != fixed_rows[3][j];
      beside_held_row inside {[7:9]};
      foreach (rows_with_default[1][j])
        beside_held_row != rows_with_default[1][j];
    }
    function new();
      rows[1] = '{1};
      rows_with_default = '{1: '{7, 8}, default: '{4, 5}};
      fixed_rows[1] = '{3, 4};
      wild_rows[1] = '{1};
      named_rows["here"] = '{1};
      keyed_rows[1][1] = 1;
      planes[1][1] = '{1};
      stacks[1] = '{'{1}};
      records[1] = '{one: 1, listed: '{1}};
      shared_rows[1] = '{1};
      by_number[1] = 10;
      with_default = '{default: 4};
      with_default[1] = 20;
      by_name["here"] = 30;
      queued = '{1, 2};
      sized = '{5, 6};
      wild[2] = 40;
    endfunction
  endclass

  initial begin
    Reader r;
    int answered;
    r = new;
    r.held_at = 5;
    r.held_at.rand_mode(0);
    answered = r.randomize();
    if (answered !== 1) $fatal(1, "randomize answered %0d", answered);
    if (r.from_number !== 0) $fatal(1, "a missing key read as %0d", r.from_number);
    if (r.from_default !== 4)
      $fatal(1, "a missing key read as %0d past the default", r.from_default);
    if (r.from_name !== 0) $fatal(1, "a missing name read as %0d", r.from_name);
    if (r.from_queue !== 0) $fatal(1, "a queue past its end read as %0d", r.from_queue);
    if (r.from_sized !== 0)
      $fatal(1, "a dynamic array past its end read as %0d", r.from_sized);
    if (r.from_wild !== 40)
      $fatal(1, "an array keyed by any value read as %0d", r.from_wild);
    if (r.from_held !== 0) $fatal(1, "a held missing key read as %0d", r.from_held);
    if (r.from_call !== 8)
      $fatal(1, "missing keys passed to a function read as %0d", r.from_call);
    if (r.from_soft !== 0)
      $fatal(1, "missing elements a soft constraint names read as %0d", r.from_soft);
    if (r.present !== 17) $fatal(1, "the elements held read as %0d", r.present);
    if (r.by_number.size() !== 1)
      $fatal(1, "the associative array holds %0d entries", r.by_number.size());
    if (r.with_default.size() !== 1)
      $fatal(1, "the array with a default holds %0d entries", r.with_default.size());
    if (r.by_name.size() !== 1)
      $fatal(1, "the array by name holds %0d entries", r.by_name.size());
    if (r.queued.size() !== 2) $fatal(1, "the queue holds %0d elements", r.queued.size());
    if (r.sized.size() !== 2)
      $fatal(1, "the dynamic array holds %0d elements", r.sized.size());
    if (r.wild.size() !== 1)
      $fatal(1, "the array keyed by any value holds %0d entries", r.wild.size());
    if (r.beside_default_row !== 6)
      $fatal(1, "a missing row iterated as its default gave %0d", r.beside_default_row);
    if (r.beside_fixed_row !== 1)
      $fatal(1, "a missing row of a fixed size gave %0d", r.beside_fixed_row);
    if (r.beside_held_row !== 9)
      $fatal(1, "a row the array holds gave %0d", r.beside_held_row);
    if (r.rows.size() !== 1)
      $fatal(1, "the array of rows holds %0d entries", r.rows.size());
    if (r.rows_with_default.size() !== 1)
      $fatal(1, "the array of rows with a default holds %0d entries",
             r.rows_with_default.size());
    if (r.fixed_rows.size() !== 1)
      $fatal(1, "the array of fixed rows holds %0d entries", r.fixed_rows.size());
    if (r.wild_rows.size() !== 1)
      $fatal(1, "the array of rows keyed by any value holds %0d entries",
             r.wild_rows.size());
    if (r.named_rows.size() !== 1)
      $fatal(1, "the array of named rows holds %0d entries", r.named_rows.size());
    if (r.keyed_rows.size() !== 1)
      $fatal(1, "the array of keyed rows holds %0d entries", r.keyed_rows.size());
    if (r.planes.size() !== 1 || r.planes[1].size() !== 1)
      $fatal(1, "the array of planes holds %0d entries, its plane %0d",
             r.planes.size(), r.planes[1].size());
    if (r.stacks.size() !== 1)
      $fatal(1, "the array of stacks holds %0d entries", r.stacks.size());
    if (r.records.size() !== 1)
      $fatal(1, "the array of records holds %0d entries", r.records.size());
    if (Reader::shared_rows.size() !== 1)
      $fatal(1, "the shared array of rows holds %0d entries",
             Reader::shared_rows.size());
    $display("All checks passed");
  end
endmodule

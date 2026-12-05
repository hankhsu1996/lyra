// A constraint reads the state variables it names as their current values (LRM
// 18.5), and reading an element an array does not hold gives the value Table
// 7-1 gives, or an associative array's own default (LRM 7.4.5, 7.8.6, 7.9.11),
// while only a write or a reference argument adds an entry (LRM 7.8.7). So a
// constraint reading such an element leaves the array as it was, whether the
// index is a constant, a state variable, a string, or a random variable the
// call does not choose (LRM 18.8), whether the array is keyed by a type or by
// any integral value (LRM 7.8.1), whether the element is an operand, a
// function's argument (LRM 18.5.11) or a soft constraint's (LRM 18.5.13), and
// an element the array does hold reads as it is.
module Top;
  class Reader;
    int by_number[int];
    int with_default[int];
    int by_name[string];
    int queued[$];
    int sized[];
    int wild[*];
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
    function new();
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
    $display("All checks passed");
  end
endmodule

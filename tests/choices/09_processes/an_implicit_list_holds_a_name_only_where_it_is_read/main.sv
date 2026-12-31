// An always_comb leaves out of its list what is "also written within the
// block" (LRM 9.2.2.2.1 b), and no other process may assign what it assigns
// (LRM 9.2.2.2). The standard does not say whether a force or a release of a
// variable is such a write. An @* adds what its statement reads, and then says
// so as every identifier that appears in the statement but for the target of
// an assignment (LRM 9.4.2.2); it does not say whether the target of a release
// or a deassign is one, nor what an array of fixed size adds where a foreach
// names it for its indices alone. Lyra's choice: only a read adds a name to a
// list, and only an assignment the block makes takes one out. So a block that
// reads a variable it also forces or releases runs again when the variable
// changes, one that only forces it does not, and an @* does not run for a
// change of what it only releases, deassigns or takes the indices of. A
// procedural assign is an assignment, so its target is out of the list though
// the block reads it, and a force another process makes of it does not run the
// block.
module Top;
  logic on = 0;

  logic read_forced = 0, read_released = 0, star_read_forced = 0;
  logic got_forced, got_released, star_got_forced;
  always_comb begin got_forced = read_forced; if (on) force read_forced = 1; end
  always_comb begin got_released = read_released; if (on) release read_released; end
  always @* begin
    star_got_forced = star_read_forced;
    if (on) force star_read_forced = 1;
  end

  logic only_forced = 0, latch_forced = 0, function_forced = 0;
  int n_only_forced = 0, n_latch_forced = 0, n_function_forced = 0;
  function automatic void force_in_function();
    if (on) force function_forced = 1;
  endfunction
  always_comb begin n_only_forced++; if (on) force only_forced = 1; end
  always_latch begin n_latch_forced++; if (on) force latch_forced = 1; end
  always_comb begin n_function_forced++; force_in_function(); end

  logic assigned = 0, got_assigned;
  int n_assigned = 0;
  always_comb begin
    n_assigned++;
    if (on) assign assigned = 1;
    got_assigned = assigned;
  end

  logic released = 0, deassigned = 0;
  int looped [4] = '{default: 0};
  int n_released = 0, n_deassigned = 0, n_looped = 0, indices;
  always @* begin n_released++; if (on) release released; end
  always @* begin n_deassigned++; if (on) deassign deassigned; end
  always @* begin
    n_looped++;
    indices = 0;
    foreach (looped[i]) if (!on) indices++;
  end

  int earlier [7];
  int later [7];
  function automatic void count_into(output int runs [7]);
    runs = '{n_only_forced, n_latch_forced, n_function_forced, n_assigned,
             n_released, n_deassigned, n_looped};
  endfunction

  initial begin
    #1;
    count_into(earlier);
    read_forced = 1;
    read_released = 1;
    star_read_forced = 1;
    only_forced = 1;
    latch_forced = 1;
    function_forced = 1;
    force assigned = 1;
    released = 1;
    deassigned = 1;
    looped[2] = 1;
    #1;
    if (assigned !== 1) $fatal(1, "the forced variable held %b", assigned);
    if (got_forced !== 1 || got_released !== 1 || star_got_forced !== 1)
      $fatal(1, "blocks reading a variable they override held %b %b %b, expected 1 each",
             got_forced, got_released, star_got_forced);
    count_into(later);
    foreach (later[i])
      if (later[i] !== earlier[i])
        $fatal(1, "a change of a name block %0d does not read ran it %0d times",
               i, later[i] - earlier[i]);
    $display("All checks passed");
  end
endmodule

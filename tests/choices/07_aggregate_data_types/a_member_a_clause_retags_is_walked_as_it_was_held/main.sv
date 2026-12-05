// A `with` clause may make the tagged union an array method walks a member of
// hold another member, which ends the array (LRM 7.3.2), and what the method
// then answers is unpredictable (LRM 7.12). Lyra keeps an array lying where the
// program can let go of it for the call, so a method reading one walks the
// elements the member held when it was called, and the clause's retagging
// changes the union alone.
module Top;
  typedef union tagged {
    int q[$];
    int n;
  } retagged_u;

  typedef int numbers_t[$];

  retagged_u u;
  numbers_t found;
  int clause_runs;
  int held_after = -1;

  function automatic bit retags(int v);
    clause_runs = clause_runs + 1;
    u = tagged n 7;
    return v == 2;
  endfunction

  initial begin
    u = tagged q '{1, 2, 3};
    clause_runs = 0;
    found = u.q.find with (retags(item));
    if (u matches tagged n .held) held_after = held;
  end

  final begin
    if (clause_runs !== 3)
      $fatal(1, "the clause ran %0d times, expected 3", clause_runs);
    if (found != numbers_t'{2})
      $fatal(1, "find answered %p, expected '{2}", found);
    if (held_after !== 7)
      $fatal(1, "the union the clause retagged held n %0d, expected 7",
             held_after);
    $display("All checks passed");
  end
endmodule

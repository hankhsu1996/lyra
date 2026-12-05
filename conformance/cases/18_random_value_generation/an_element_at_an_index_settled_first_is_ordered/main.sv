// An element of a random array is a random variable (LRM 18.4), so an
// ordering may name one (LRM 18.5.9). Where its index is a value the call
// settles before the rest -- an array's size (LRM 18.5.7.1), or a variable a
// function is handed (LRM 18.5.11) -- the element is one fixed element by the
// time the ordering is used, and it is chosen first. Under `e -> d == 0`,
// choosing e first sets it about half the time, where drawing it with d would
// set it about once in 257.
module Top;
  class Sized;
    rand bit q[];
    rand bit [7:0] d;
    constraint c {
      q.size() inside {[1:4]};
      q[q.size() - 1] -> d == 0;
      solve q[q.size() - 1] before d;
    }
  endclass

  class Handed;
    rand bit picks[4];
    rand bit [1:0] k;
    rand bit [7:0] d;
    function int one(bit [1:0] at);
      return 1;
    endfunction
    constraint c {
      one(k) == 1;
      picks[k] -> d == 0;
      solve picks[k] before d;
    }
  endclass

  int calls;
  int violations;
  int last_set;
  int picked_set;

  initial begin
    Sized s;
    Handed h;
    s = new;
    h = new;
    calls = -1;
    violations = -1;
    last_set = -1;
    picked_set = -1;

    calls = 0;
    violations = 0;
    last_set = 0;
    picked_set = 0;
    for (int n = 0; n < 400; n++) begin
      calls += s.randomize();
      if (s.q[s.q.size() - 1] && s.d != 0) violations++;
      last_set += s.q[s.q.size() - 1];
      calls += h.randomize();
      if (h.picks[h.k] && h.d != 0) violations++;
      picked_set += h.picks[h.k];
    end

    if (calls !== 800) $fatal(1, "%0d of 800 calls succeeded", calls);
    if (violations !== 0) $fatal(1, "%0d constraint violations", violations);
    if (last_set < 150 || last_set > 250)
      $fatal(1, "the last element was set %0d times in 400", last_set);
    if (picked_set < 150 || picked_set > 250)
      $fatal(1, "the element k names was set %0d times in 400", picked_set);
    $display("All checks passed");
  end
endmodule

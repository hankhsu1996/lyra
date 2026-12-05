// A foreach over an associative array names the array once and steps to the
// key after the one it visited (LRM 12.7.3), and the results are undefined
// where the array changes while it is walked. Lyra reads the array through the
// tagged union's member at each step, so a body that makes the union hold
// another member and then this one again, holding a new array, leaves the walk
// stepping through the new array from the key it visited last.
module Top;
  typedef int keyed_t[int];
  typedef int keys_t[$];

  typedef union tagged {
    int none;
    keyed_t keyed;
  } box_t;

  box_t b;
  keys_t visited;

  initial begin
    b = tagged keyed '{1: 10, 2: 20, 3: 30};
    foreach (b.keyed[k]) begin
      visited.push_back(k);
      if (k == 1) begin
        b = tagged none 0;
        b = tagged keyed '{1: 0, 5: 50};
      end
    end
  end

  final begin
    if (visited != keys_t'{1, 5})
      $fatal(1, "the walk visited %p, expected '{1, 5}", visited);
    $display("All checks passed");
  end
endmodule

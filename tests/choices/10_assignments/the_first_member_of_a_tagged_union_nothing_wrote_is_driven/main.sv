// An uninitialized variable of tagged union type is undefined, its tag included
// (LRM 11.9), so the standard does not settle whether a write of a member is
// consistent with the tag before anything wrote the union. Lyra's
// uninitialized tagged union holds its first member at its default, so a
// continuous assignment driving that member writes it (LRM 10.3), each time
// what it assigns changes.
module Top;
  typedef union tagged {
    int a;
    int b;
  } choice_t;

  choice_t u;
  int x = 3;
  int first_seen = -1;
  int second_seen = -1;

  assign u.a = x;

  initial begin
    #1;
    first_seen = u.a;
    x = 5;
    #1;
    second_seen = u.a;
  end

  final begin
    if (first_seen !== 3)
      $fatal(1, "the driven member read %0d, expected 3", first_seen);
    if (second_seen !== 5)
      $fatal(1, "the member read %0d once its driver changed, expected 5",
             second_seen);
    $display("All checks passed");
  end
endmodule

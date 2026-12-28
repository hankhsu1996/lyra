// The seed of a distribution function is an inout argument (LRM 20.14.2), so it
// is anything a value can be both read from and assigned to (LRM 13.5), a
// concatenation of variables among them (LRM 11.4.12): its members are read as
// one value, and the value the draw leaves is written back across them. The
// generation algorithm is part of the standard, stated as C source in Annex N,
// so the numbers and the seeds below are the ones any conforming simulator
// gives, however many variables hold the seed.
interface Halves;
  logic [15:0] upper, lower;
  modport joined(output .seed({upper, lower}));
endinterface

module Through (
    Halves.joined port
);
  int drawn;
  initial begin
    #1;
    repeat (3) drawn = $dist_uniform(port.seed, -3, 3);
  end
endmodule

module Top;
  typedef struct packed {
    logic [15:0] upper;
    bit [15:0] lower;
  } halves_t;

  Halves halves ();
  Through through (.port(halves));

  bit [7:0] top;
  logic [22:0] middle;
  logic last;
  logic [15:0] parts[2];
  halves_t pair;
  int drawn;

  function automatic void check(string what, int seed, int expected,
                                int expected_seed);
    if (drawn !== expected || seed !== expected_seed)
      $fatal(1, "%s drew %0d and left the seed %0d, expected %0d and %0d", what,
             drawn, seed, expected, expected_seed);
  endfunction

  initial begin
    {top, middle, last} = 7;
    repeat (3) drawn = $dist_uniform({top, middle, last}, -3, 3);
    check("$dist_uniform", {top, middle, last}, 1, -1386778934);

    {top, middle, last} = 1;
    repeat (3) drawn = $dist_normal({top, middle, last}, 100, 10);
    check("$dist_normal", {top, middle, last}, 102, 797919023);

    {top, middle, last} = 1;
    repeat (3) drawn = $dist_exponential({top, middle, last}, 5);
    check("$dist_exponential", {top, middle, last}, 1, -1017563188);

    {top, middle, last} = 1;
    repeat (3) drawn = $dist_poisson({top, middle, last}, 4);
    check("$dist_poisson", {top, middle, last}, 6, -1551342684);

    {top, middle, last} = 1;
    repeat (3) drawn = $dist_chi_square({top, middle, last}, 3);
    check("$dist_chi_square", {top, middle, last}, 1, -1551342684);

    {top, middle, last} = 1;
    repeat (3) drawn = $dist_t({top, middle, last}, 5);
    check("$dist_t", {top, middle, last}, 2, 1692139853);

    {top, middle, last} = 1;
    repeat (3) drawn = $dist_erlang({top, middle, last}, 3, 10);
    check("$dist_erlang", {top, middle, last}, 6, -505977370);

    // Bounds that describe no interval leave the seed as it was.
    {top, middle, last} = 99;
    drawn = $dist_uniform({top, middle, last}, 50, 10);
    check("an empty interval", {top, middle, last}, 50, 99);

    {top, middle, last} = 7;
    repeat (3) drawn = $dist_uniform({top, {middle, last}}, -3, 3);
    check("a nested concatenation", {top, middle, last}, 1, -1386778934);

    {parts[1], parts[0]} = 7;
    repeat (3) drawn = $dist_uniform({parts[1], parts[0]}, -3, 3);
    check("elements of an array", {parts[1], parts[0]}, 1, -1386778934);

    {pair.lower, pair.upper} = 7;
    repeat (3) drawn = $dist_uniform({pair.lower, pair.upper}, -3, 3);
    check("members of a structure, exchanged", {pair.lower, pair.upper}, 1,
          -1386778934);

    // An assignment pattern of a packed type may be assigned to as well (LRM
    // 10.9).
    {parts[0], parts[1]} = 7;
    repeat (3) drawn = $dist_uniform(halves_t'{parts[0], parts[1]}, -3, 3);
    check("an assignment pattern", {parts[0], parts[1]}, 1, -1386778934);

    // A name a modport gives a concatenation stands for it (LRM 25.5.4).
    {halves.upper, halves.lower} = 7;
    #2;
    drawn = through.drawn;
    check("a modport's name", {halves.upper, halves.lower}, 1, -1386778934);
    $display("All checks passed");
  end
endmodule

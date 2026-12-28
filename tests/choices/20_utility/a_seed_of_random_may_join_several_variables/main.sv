// LRM 20.14.1 says the seed of `$random` "shall be an integral variable", which
// a concatenation of variables is not, and the front end accepts one. LRM
// 20.14.2 makes the seed of a distribution function an inout argument and only
// recommends a variable, so a concatenation has a meaning there: it is read as
// one value, and the advanced seed is written back across its members. Lyra
// gives the seed of `$random` that same meaning. This case holds Lyra to that.
module Top;
  logic [15:0] upper, lower;
  int drawn;

  initial begin
    {upper, lower} = 7;

    drawn = $random({upper, lower});
    if (drawn !== -2146999808 || {upper, lower} !== 32'h0007609c)
      $fatal(1, "the first draw was %0d and left %h%h", drawn, upper, lower);

    drawn = $random({upper, lower});
    if (drawn !== 1181502348 || {upper, lower} !== 32'hc66c48ed)
      $fatal(1, "the second draw was %0d and left %h%h", drawn, upper, lower);

    drawn = $random({upper, lower});
    if (drawn !== 760705370 || {upper, lower} !== 32'had576eca)
      $fatal(1, "the third draw was %0d and left %h%h", drawn, upper, lower);
    $display("All checks passed");
  end
endmodule

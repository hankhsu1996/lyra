// @rejected:
//
// Each queue method leaves the queue variable holding what an assignment to it
// would (LRM 7.10.4), and a `const` variable cannot be assigned a value
// anywhere other than in its declaration (LRM 6.20.6), so a conforming tool
// rejects this program.
module Top;
  initial begin
    const automatic int kept[$] = '{1, 2};
    kept.push_back(3);
    $display("the program the standard rejects ran");
  end
endmodule

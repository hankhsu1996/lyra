// @measure: run
// @work: call
//
// Each call draws one name of 512 that is in a list of 300 and out of another
// of eight, the second differing from call to call, so what a call costs is
// reading the lists and drawing from what they leave.
module Top;
  class Pick;
    rand bit [15:0] name;
    bit [15:0] allowed[$], barred[$];
    constraint legal {
      name < 512;
      name inside {allowed};
      !(name inside {barred});
    }
  endclass

  initial begin
    int num_calls;
    int drawn;
    int zero;
    automatic Pick p = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    for (int i = 0; i < 300; i++) p.allowed.push_back(16'(i));
    for (int i = 0; i < 8; i++) p.barred.push_back(16'(i * 3));
    drawn = 0;
    zero = 0;
    for (int n = 0; n < num_calls; n++) begin
      p.barred[0] = 16'(n % 300);
      if (p.randomize()) drawn++;
      if (p.name == 0) zero++;
    end

    $display("name-in-a-list done: drawn=%0d zero=%0d", drawn, zero);
    $finish;
  end
endmodule

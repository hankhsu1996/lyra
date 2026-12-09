// A relative tolerance range is [A-T : A+T] with T the tolerance A*B/100.0
// (LRM 11.4.13), which holds of every answer however A is decided, a random
// variable included: 10% of a center from 100 to 200 is 10 to 20.
module Top;
  class Scaled;
    rand bit [7:0] center;
    rand bit [7:0] near;
    constraint c {
      center inside {[100:200]};
      near inside {[center +%- 10]};
    }
  endclass

  int calls;
  int violations;

  initial begin
    Scaled s;
    s = new;
    calls = 0;
    violations = 0;
    for (int n = 0; n < 200; n++) begin
      int spread;
      calls += s.randomize();
      spread = s.center / 10;
      if (s.near + spread < s.center || s.near > s.center + spread) violations++;
    end
  end

  final begin
    if (calls !== 200) $fatal(1, "%0d of 200 calls succeeded", calls);
    if (violations !== 0) $fatal(1, "%0d draws fell outside their range", violations);
    $display("All checks passed");
  end
endmodule

// Calls to `randomize()` in one instance are independent of the calls made in
// others and of every other randomize function (LRM 18.14.3), and an object
// seeded by hand draws from that seed alone (LRM 18.14.1). So one seed gives one
// run of values, whether the calls are the first of their kind or follow others
// that asked the same, asked something else, or failed.
module Top;
  localparam int kCalls = 6;

  class Fields;
    rand bit [31:0] address;
    rand bit [7:0] length;
    rand bit [2:0] kind;
    rand bit [4:0] a, b, c;
    rand bit [3:0] d[];
    bit [4:0] listed[4] = '{0, 2, 3, 4};
    bit [7:0] most = 64;
    constraint legal {
      length inside {[8'd1 : most]};
      kind == 2 -> address[1:0] == 0;
      !(a inside {listed});
      b != c;
      a + b + c < 40;
      d.size() inside {[1:4]};
      foreach (d[i]) d[i] != 4'(kind);
      kind dist {[0:3] := 2, [4:7] :/ 1};
      soft address < 1000;
    }

    function string values();
      return $sformatf("%h %0d %0d %0d %0d %0d %p", address, length, kind, a, b, c, d);
    endfunction
  endclass

  // The values `f`, holding no element, takes in some calls after `seed`, one of
  // which asks for more than the constraints of its class.
  function automatic void draw(Fields f, int seed, output string drawn[kCalls]);
    f.d.delete();
    f.srandom(seed);
    foreach (drawn[n]) begin
      f.listed[1] = 5'(n);
      f.most = 8'(64 - n);
      if (n == 4) begin
        if (!f.randomize() with { address > 2000; }) $fatal(1, "call %0d", n);
      end else begin
        if (!f.randomize()) $fatal(1, "call %0d", n);
      end
      drawn[n] = f.values();
    end
  endfunction

  initial begin
    automatic Fields first = new;
    automatic Fields other = new;
    automatic Fields later;
    string wanted[kCalls], drawn[kCalls];
    draw(first, 7, wanted);

    for (int n = 0; n < 40; n++) begin
      other.listed[n % 4] = 5'(n);
      other.most = 8'(n);
      // Nothing lies from one to zero.
      if (other.randomize() !== (n != 0))
        $fatal(1, "the call for at most %0d answered otherwise", n);
    end

    later = new;
    draw(later, 7, drawn);
    foreach (drawn[n])
      if (drawn[n] != wanted[n])
        $fatal(1, "another object's call %0d gave %s, not %s", n, drawn[n], wanted[n]);
    draw(first, 7, drawn);
    foreach (drawn[n])
      if (drawn[n] != wanted[n])
        $fatal(1, "the object's call %0d gave %s, not %s", n, drawn[n], wanted[n]);
    $display("All checks passed");
  end
endmodule

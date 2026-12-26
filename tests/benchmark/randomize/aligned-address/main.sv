// @measure: run
// @work: call
//
// Each call draws an address in a window that moves with the call, so no answer
// kept from an earlier call serves it, and says by a remainder whether it is
// aligned to a size it draws too. The divisor is a power of two by its text in
// one constraint and by a list in another, so what this costs past a mask is
// dividing.
module Top;
  class Access;
    rand bit [1:0] size;
    rand bit [3:0] beat;
    rand bit [63:0] address;
    rand bit [63:0] offset;
    rand bit aligned;
    bit [63:0] base;
    constraint window {
      address >= base;
      address < base + 64'h1000;
      offset < 64'h1000;
    }
    constraint beats { beat inside {1, 2, 4, 8}; }
    constraint often { aligned dist {1 := 80, 0 := 20}; }
    constraint alignment {
      aligned == ((address % (64'd1 << size)) == 0);
      offset % beat == 0;
    }
  endclass

  initial begin
    int num_calls;
    int drawn;
    int aligned;
    automatic Access access = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    drawn = 0;
    aligned = 0;
    for (int n = 0; n < num_calls; n++) begin
      access.base = 64'h12_3456_7000 + 64'h1040 * n;
      if (access.randomize()) drawn++;
      if (access.aligned) aligned++;
    end

    $display("aligned-address done: drawn=%0d aligned=%0d", drawn, aligned);
    $finish;
  end
endmodule

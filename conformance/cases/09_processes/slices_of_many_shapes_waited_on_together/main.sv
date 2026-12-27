// A wait for a change of a slice is told of a change exactly where a bit of the
// slice changed (LRM 9.4.2), whatever other slices of the variable are waited
// on. So the count of each wait is held to one worked out from the bits alone,
// over many variables, each with a few slices of its own whose ends are drawn
// so that slices often share an end, miss one another by a bit, or hold one
// another. The bits changed are drawn the same way, one, two or all of those
// between two places at a time.
//
// Each change is let settle before the next, so a wait stands again for it.
module Top;
  localparam int Variables = 400;
  localparam int Slices = 4;
  localparam int Width = 288;
  localparam int Changes = 60;

  // A number that follows from `n` alone and looks like any other.
  function automatic int unsigned drawn(int unsigned n);
    drawn = (n + 1) * 32'd2654435761;
    drawn ^= drawn >> 15;
    drawn *= 32'd2246822519;
    drawn ^= drawn >> 13;
  endfunction

  // A bit at or beside one of a few places in the variable.
  function automatic int place(int unsigned n);
    int unsigned number = drawn(n);
    place = 32 * int'(number % 9) + int'((number / 9) % 3) - 1;
    if (place < 0) place = 0;
  endfunction

  // The other end of a slice from `one`: as often a few bits on as anywhere.
  function automatic int other_end(int one, int unsigned n);
    int unsigned number = drawn(n);
    other_end = number % 2 == 0 ? place(n) : one + int'((number / 2) % 40);
    if (other_end > Width - 1) other_end = Width - 1;
  endfunction

  function automatic logic [Width-1:0] bits_between(int one, int other);
    bits_between = '0;
    for (int i = 0; i < Width; i++)
      bits_between[i] = one < other ? (i >= one && i <= other) : (i >= other && i <= one);
  endfunction

  int checked = 0;

  for (genvar n = 0; n < Variables; n++) begin : variable
    logic [Width-1:0] v = '0;
    int told[Slices] = '{default: 0};
    logic [Width-1:0] held[Slices];

    for (genvar s = 0; s < Slices; s++) begin : slice
      localparam int One = place(1000 + 2 * (Slices * n + s));
      localparam int Other = other_end(One, 1001 + 2 * (Slices * n + s));
      localparam int Low = One < Other ? One : Other;
      localparam int High = One < Other ? Other : One;
      initial held[s] = bits_between(Low, High);
      always @(v[High:Low]) told[s]++;
    end

    initial begin
      automatic int expected[Slices] = '{default: 0};
      automatic logic [Width-1:0] change;
      #1;
      for (int c = 0; c < Changes; c++) begin
        automatic int unsigned number = 100000 + 2 * (Changes * n + c);
        automatic int one = place(number);
        automatic int other = place(number + 1);
        change = '0;
        case (c % 3)
          0: change[one] = 1'b1;
          1: begin
            change[one] = 1'b1;
            change[other] = 1'b1;
          end
          2: change = bits_between(one, other);
        endcase
        v = v ^ change;
        #1;
        foreach (expected[s]) begin
          if ((change & held[s]) != '0) expected[s]++;
          if (told[s] !== expected[s])
            $fatal(1, "variable %0d, slice %0d of bits %h: told %0d times, expected %0d", n, s,
                   held[s], told[s], expected[s]);
        end
      end
      checked++;
    end
  end

  initial begin
    #(Changes + 2);
    if (checked !== Variables) $fatal(1, "%0d variables checked", checked);
    $display("All checks passed");
    $finish;
  end
endmodule

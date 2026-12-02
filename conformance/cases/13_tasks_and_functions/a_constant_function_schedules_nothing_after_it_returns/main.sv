// @rejected:
//
// A constant function shall not contain a statement that directly schedules
// an event to execute after the function has returned (LRM 13.4.3), and a
// nonblocking assignment schedules its update for later in the time step (LRM
// 10.4.2), so `f` is no constant function, a local parameter cannot be set to
// a call of it, and a conforming tool rejects this program.
module Top;
  function int f(int a);
    int l;
    l = 0;
    l <= a;
    return l;
  endfunction

  localparam int P = f(7);

  initial $display("the program the standard rejects ran with P=%0d", P);
endmodule

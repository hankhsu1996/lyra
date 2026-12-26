// An argument of an imported subroutine behaves as copied in at the call and
// copied out at the return, however it is passed (LRM 35.6.1). So while the
// call runs, an input keeps the value it had at the call though an exported
// function writes the actual, and what the foreign side has written to an
// output or an inout is not in the actual yet. At the return the actual takes
// the formal's value, written or not, and only that one change of value is an
// event (LRM 35.6.2, 9.4.2). An imported task's outputs land when it returns,
// after the time its exported tasks took.
module Top;
  timeunit 1ns;
  timeprecision 1ns;

  import "DPI-C" context function void write_then_ask(
      output int o, output int actual_during);
  import "DPI-C" context function void change_both(
      inout int io, output int first, output int second);
  import "DPI-C" context function void clear_where_asked(
      inout int io, input int asked);
  import "DPI-C" context function void read_array_twice(
      input int a[0:2], output int before_it, output int after_it);
  import "DPI-C" context function void read_vector_twice(
      input logic [63:0] v, output int before_it, output int after_it);
  import "DPI-C" context function void read_open_array_twice(
      input int a[], output int before_it, output int after_it);
  import "DPI-C" function void write_then_read(
      output bit [63:0] o, input bit [63:0] i, output bit [63:0] seen);
  import "DPI-C" function int restore(inout int io);
  import "DPI-C" function void pulse(inout bit b);
  import "DPI-C" function void raise(output bit b);
  import "DPI-C" context task write_then_wait(output int o);

  export "DPI-C" function get_x;
  export "DPI-C" function set_x;
  export "DPI-C" function set_element;
  export "DPI-C" function set_low_word;
  export "DPI-C" task hold;

  int x;
  int elements[0:2] = '{1, 2, 3};
  logic [63:0] vector = 64'h1111_2222_3333_4444;
  bit [63:0] both_ways = 64'h1111_2222_3333_4444;
  bit [63:0] seen;
  int late = 3;
  bit pulsed, raised;
  int first, second;
  int sets, x_changes, pulses, rises;
  int follows;
  longint late_changed_at = -1;

  assign follows = x + 1;
  always @(x) x_changes++;
  always @(posedge pulsed) pulses++;
  always @(posedge raised) rises++;
  always @(late) late_changed_at = $time;

  function int get_x();
    return x;
  endfunction

  function void set_x(input int v);
    x = v;
    sets++;
  endfunction

  function void set_element(input int i, input int v);
    elements[i] = v;
  endfunction

  function void set_low_word(input int v);
    vector[31:0] = v;
  endfunction

  task hold(input int n);
    #n;
  endtask

  function automatic void check(
      string what, logic [63:0] got, logic [63:0] want);
    if (got !== want) $fatal(1, "%s was %0h, expected %0h", what, got, want);
  endfunction

  initial begin
    #1;
    x = 7;
    write_then_ask(x, first);
    check("the actual while the call runs", first, 7);
    check("the output actual", x, 99);
    #1;
    check("what follows the output actual", follows, 100);

    x = 7;
    change_both(x, first, second);
    check("the inout as it arrived", first, 7);
    check("the inout after the actual was written", second, 1);
    check("the inout actual", x, 8);
    x = 7;
    clear_where_asked(x, 0);
    check("an inout the foreign side left alone", x, 7);
    check("the writes of the actual during the calls", sets, 2);

    first = -1;
    second = -1;
    read_array_twice(elements, first, second);
    check("the array element", first, 2);
    check("the array element after a write", second, 2);
    check("the actual's element", elements[1], 500);
    first = -1;
    second = -1;
    read_vector_twice(vector, first, second);
    check("the vector", first, 32'h3333_4444);
    check("the vector after a write", second, 32'h3333_4444);
    check("the actual vector", vector[31:0], 5);
    elements = '{1, 2, 3};
    first = -1;
    second = -1;
    read_open_array_twice(elements, first, second);
    check("the open array element", first, 2);
    check("the open array element after a write", second, 2);
    check("the open array actual's element", elements[1], 500);

    write_then_read(both_ways, both_ways, seen);
    check("an input beside an output of one actual", seen,
          64'h1111_2222_3333_4444);
    check("the output of that actual", both_ways, 64'hFFFF_0000_FFFF_0000);

    #1;
    x_changes = 0;
    check("the value put back", restore(x), 7);
    pulse(pulsed);
    raise(raised);
    #1;
    check("changes of a value put back", x_changes, 0);
    check("edges of a pulse within the call", pulses, 0);
    check("edges of a value left raised", rises, 1);

    late_changed_at = -1;
    fork
      write_then_wait(late);
      begin
        #5;
        check("a task's output before its return", late, 3);
      end
    join
    first = int'($time);
    #1;
    check("a task's output", late, 5);
    check("the time it changed", late_changed_at, first);
    $display("All checks passed");
  end
endmodule

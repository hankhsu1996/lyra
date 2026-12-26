// An exported function takes and returns the types an imported one does (LRM
// 35.5.5, 35.5.6, 35.7), in the same C forms: an input by value, an output or
// an inout by a pointer the foreign caller supplies, and a result by value (LRM
// Annex H.8.7, H.8.8, H.8.9). Each function below takes one type in all four
// positions, at values that a wrong width or signedness changes. An input is
// the function's own copy, so assigning to one changes nothing the caller
// holds, by value or by pointer (LRM 13.5.1, Annex H.8.7).
module Top;
  import "DPI-C" context function int drive();

  export "DPI-C" function pass_byte;
  export "DPI-C" function pass_byte_unsigned;
  export "DPI-C" function pass_shortint;
  export "DPI-C" function pass_shortint_unsigned;
  export "DPI-C" function pass_int;
  export "DPI-C" function pass_int_unsigned;
  export "DPI-C" function pass_longint;
  export "DPI-C" function pass_longint_unsigned;
  export "DPI-C" function pass_real;
  export "DPI-C" function pass_shortreal;
  export "DPI-C" function pass_bit;
  export "DPI-C" function pass_logic;
  export "DPI-C" function pass_chandle;
  export "DPI-C" function pass_packed;
  export "DPI-C" function add_integer_and_time;
  export "DPI-C" function overwrite_array;

  function byte pass_byte(input byte i, output byte o, inout byte io);
    o = i + 1;
    io = io + 2;
    return -8'sd128;
  endfunction

  function byte unsigned pass_byte_unsigned(
      input byte unsigned i, output byte unsigned o, inout byte unsigned io);
    o = i - 1;
    io = io + 2;
    return 8'd200;
  endfunction

  function shortint pass_shortint(
      input shortint i, output shortint o, inout shortint io);
    o = i + 1;
    io = io + 2;
    return -16'sd32768;
  endfunction

  function shortint unsigned pass_shortint_unsigned(
      input shortint unsigned i, output shortint unsigned o,
      inout shortint unsigned io);
    o = i - 1;
    io = io + 2;
    return 16'd65535;
  endfunction

  function int pass_int(input int i, output int o, inout int io);
    o = i + 1;
    io = io + 2;
    return 32'sh8000_0000;
  endfunction

  function int unsigned pass_int_unsigned(
      input int unsigned i, output int unsigned o, inout int unsigned io);
    o = i - 1;
    io = io + 2;
    return 32'hFFFF_FFFF;
  endfunction

  function longint pass_longint(
      input longint i, output longint o, inout longint io);
    o = i + 1;
    io = io + 2;
    return -64'sd9000000000;
  endfunction

  function longint unsigned pass_longint_unsigned(
      input longint unsigned i, output longint unsigned o,
      inout longint unsigned io);
    o = i - 1;
    io = io + 2;
    return 64'hFFFF_FFFF_FFFF_FFFE;
  endfunction

  function real pass_real(input real i, output real o, inout real io);
    o = i + 1.0;
    io = io + 2.0;
    return -0.75;
  endfunction

  function shortreal pass_shortreal(
      input shortreal i, output shortreal o, inout shortreal io);
    o = i + 1.0;
    io = io + 2.0;
    return -0.75;
  endfunction

  function bit pass_bit(input bit i, output bit o, inout bit io);
    o = i;
    io = ~io;
    return 1'b1;
  endfunction

  function logic pass_logic(input logic i, output logic o, inout logic io);
    o = i;
    io = (io === 1'bz) ? 1'b1 : 1'b0;
    return 1'bx;
  endfunction

  function chandle pass_chandle(
      input chandle i, output chandle o, inout chandle io);
    o = i;
    io = null;
    return i;
  endfunction

  function void pass_packed(
      input logic [39:0] i, output logic [39:0] o, inout bit [4:0] io);
    o = i + 1;
    i = '0;
    io = ~io;
  endfunction

  function int add_integer_and_time(input integer i, input time t);
    return i + int'(t[63:32]) + int'(t[31:0]);
  endfunction

  function void overwrite_array(
      input int i[3:1], output int o[3:1], inout int io[3:1]);
    for (int k = 1; k <= 3; k++) o[k] = i[k] * 10;
    io[3] = io[3] + io[1];
    i[1] = 1000;
  endfunction

  int first_failure = -1;

  initial first_failure = drive();

  final begin
    if (first_failure !== 0)
      $fatal(1, "the foreign side's check %0d failed", first_failure);
    $display("All checks passed");
  end
endmodule

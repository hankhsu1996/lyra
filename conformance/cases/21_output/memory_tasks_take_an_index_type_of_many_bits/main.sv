// The index of an associative array a memory task takes is of any integral type
// (LRM 21.4.1, 21.5.3), and an address in the file is any hexadecimal number
// (LRM 21.4), so an index of 100 bits is written out and read back whole.
module Top;
  bit [7:0] source[bit [99:0]];
  bit [7:0] loaded[bit [99:0]];

  initial begin
    source[5] = 8'h05;
    source[100'hffff_ffff_ffff_ffff] = 8'h64;
    source[100'h1_0000_0000_0000_0005] = 8'h65;
    source[100'hf_ffff_ffff_ffff_ffff_ffff_ffff] = 8'h99;
    $writememh("wide.hex", source);
    $readmemh("wide.hex", loaded);
    if (loaded != source)
      $fatal(1, "a dump at indices of 100 bits reloaded as %p", loaded);
    $display("All checks passed");
  end
endmodule

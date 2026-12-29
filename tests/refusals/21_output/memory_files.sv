module Top;
  logic [7:0] flat[4];
  logic [7:0] rows[2][2];
  logic [7:0] uneven[2][];
  logic [7:0] by_number[int];
  logic [7:0] by_wide[bit [99:0]];
  logic [7:0] by_anything[*];
  struct {logic [7:0] a;} records[2];
  int file, count;

  initial count = $fread(flat, file);
  initial count = $fread(rows, file);  // refused: '$fread' into a memory of more than one dimension, or of words that are not integral, is not yet supported
  initial count = $fread(records, file);  // refused: '$fread' into a memory of more than one dimension, or of words that are not integral, is not yet supported
  initial $readmemh("memory.hex", rows);
  initial $readmemh("memory.hex", by_number);
  initial $readmemh("memory.hex", by_wide);  // refused: '$readmemh' with an associative array whose index type is wider than 64 bits is not yet supported
  initial $readmemh("memory.hex", uneven);  // refused: '$readmemh' with a memory of more than one dimension, one of them not of fixed size, is not yet supported
  initial $writememh("memory.hex", by_anything);  // refused: '$writememh' with an associative array that declares no integral index type is not yet supported
endmodule

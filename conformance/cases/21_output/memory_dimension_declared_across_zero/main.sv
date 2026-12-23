// The bounds of a memory's dimension are any integers (LRM 7.4.2), so a
// dimension may be declared [0:-1], which is two words, addressed -1 and 0. A
// memory task moves words from the lowest address toward the highest, in every
// dimension (LRM 21.4.3, 21.5), and $fread does over the one dimension it takes
// (LRM 21.3.4.4). A dynamic array holding no element has no address, so nothing
// is loaded into it or written from it (LRM 21.4).
module Top;
  logic [7:0] alone[0:-1];
  logic [7:0] windowed[0:-1];
  logic [7:0] inner[0:1][0:-1];
  logic [7:0] outer[0:-1][0:1];
  logic [7:0] ascending[-1:0];
  logic [7:0] descending[1:0];
  logic [7:0] single[5:5];
  logic [7:0] sliced[2:-1];
  logic [7:0] copied[0:1][0:-1];
  logic [7:0] none[];

  bit [7:0] read[0:-1];
  bit [7:0] read_from[0:-1];
  bit [7:0] read_single[5:5];
  bit [7:0] read_slice[2:-1];
  int count;
  int fd;
  int c;

  task automatic write_file(string name, string text);
    fd = $fopen(name, "w");
    $fwrite(fd, "%s", text);
    $fclose(fd);
  endtask

  initial begin
    write_file("two.hex", "11 22\n");
    write_file("four.hex", "11 22 33 44\n");
    write_file("one.hex", "77\n");
    write_file("two.bin", "AB");

    $readmemh("two.hex", alone);
    if (alone[-1] !== 8'h11 || alone[0] !== 8'h22)
      $fatal(1, "alone is %h %h, expected 11 22", alone[-1], alone[0]);

    // The addresses run from the start named to the finish named.
    $readmemh("two.hex", windowed, 0, -1);
    if (windowed[0] !== 8'h11 || windowed[-1] !== 8'h22)
      $fatal(1, "windowed is %h %h, expected 11 22", windowed[0],
             windowed[-1]);

    $readmemh("two.hex", ascending);
    if (ascending[-1] !== 8'h11 || ascending[0] !== 8'h22)
      $fatal(1, "ascending is %h %h, expected 11 22", ascending[-1],
             ascending[0]);
    $readmemh("two.hex", descending);
    if (descending[0] !== 8'h11 || descending[1] !== 8'h22)
      $fatal(1, "descending is %h %h, expected 11 22", descending[0],
             descending[1]);
    $readmemh("one.hex", single);
    if (single[5] !== 8'h77) $fatal(1, "single is %h, expected 77", single[5]);

    $readmemh("two.hex", sliced[0:-1]);
    if (sliced[-1] !== 8'h11 || sliced[0] !== 8'h22)
      $fatal(1, "sliced is %h %h, expected 11 22", sliced[-1], sliced[0]);
    if (sliced[1] !== 8'hxx || sliced[2] !== 8'hxx)
      $fatal(1, "the rest of sliced is %h %h, expected it unwritten",
             sliced[1], sliced[2]);

    $readmemh("four.hex", inner);
    if (inner[0][-1] !== 8'h11 || inner[0][0] !== 8'h22 ||
        inner[1][-1] !== 8'h33 || inner[1][0] !== 8'h44)
      $fatal(1, "inner is %h %h %h %h, expected 11 22 33 44", inner[0][-1],
             inner[0][0], inner[1][-1], inner[1][0]);
    $readmemh("four.hex", outer);
    if (outer[-1][0] !== 8'h11 || outer[-1][1] !== 8'h22 ||
        outer[0][0] !== 8'h33 || outer[0][1] !== 8'h44)
      $fatal(1, "outer is %h %h %h %h, expected 11 22 33 44", outer[-1][0],
             outer[-1][1], outer[0][0], outer[0][1]);

    // What a dump wrote loads back.
    $writememh("inner.hex", inner);
    $readmemh("inner.hex", copied);
    if (copied[0][-1] !== 8'h11 || copied[0][0] !== 8'h22 ||
        copied[1][-1] !== 8'h33 || copied[1][0] !== 8'h44)
      $fatal(1, "copied is %h %h %h %h, expected 11 22 33 44", copied[0][-1],
             copied[0][0], copied[1][-1], copied[1][0]);

    $readmemh("two.hex", none);
    if (none.size() !== 0)
      $fatal(1, "a load gave an empty array %0d elements", none.size());
    $writememh("none.hex", none);
    fd = $fopen("none.hex", "r");
    if (fd === 0) $fatal(1, "no file was written for an empty array");
    count = $fscanf(fd, "%h", c);
    if (count !== -1)
      $fatal(1, "a word was written for an empty array: %h", c);
    $fclose(fd);

    fd = $fopen("two.bin", "r");
    count = $fread(read, fd);
    $fclose(fd);
    if (count !== 2 || read[-1] !== "A" || read[0] !== "B")
      $fatal(1, "read %0d bytes as %h %h, expected 2 as 41 42", count,
             read[-1], read[0]);

    fd = $fopen("two.bin", "r");
    count = $fread(read_from, fd, 0);
    $fclose(fd);
    if (count !== 1 || read_from[-1] !== 8'h00 || read_from[0] !== "A")
      $fatal(1, "read %0d bytes from 0 as %h %h, expected 1 as 00 41", count,
             read_from[-1], read_from[0]);

    fd = $fopen("two.bin", "r");
    count = $fread(read_single, fd);
    $fclose(fd);
    if (count !== 1 || read_single[5] !== "A")
      $fatal(1, "read %0d bytes as %h, expected 1 as 41", count,
             read_single[5]);

    // A slice of one element.
    fd = $fopen("two.bin", "r");
    count = $fread(read_slice[-1:-1], fd);
    $fclose(fd);
    if (count !== 1 || read_slice[-1] !== "A" || read_slice[0] !== 8'h00)
      $fatal(1, "read %0d bytes as %h %h, expected 1 as 41 00", count,
             read_slice[-1], read_slice[0]);
    $display("All checks passed");
  end
endmodule

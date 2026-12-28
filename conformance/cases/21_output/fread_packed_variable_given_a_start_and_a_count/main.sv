// A start and a count are ignored when $fread loads an integral variable (LRM
// 21.3.4.4): the variable takes as many bytes as it holds from where the file
// stands, whatever the two say. Either may be left out. They are arguments like
// any other, so a function called in one is called once.
module Top;
  int fd;
  int calls;

  logic [31:0] both;
  logic [15:0] only_a_count;
  logic [7:0] only_a_start;
  int both_count;
  int only_a_count_count;
  int only_a_start_count;

  function automatic int counted(int value);
    calls++;
    return value;
  endfunction

  initial begin
    fd = $fopen("ignored.bin", "wb");
    $fwrite(fd, "ABCDEFGH");
    $fclose(fd);

    fd = $fopen("ignored.bin", "rb");
    both_count = $fread(both, fd, counted(3), counted(1));
    only_a_count_count = $fread(only_a_count, fd, , 0);
    only_a_start_count = $fread(only_a_start, fd, -1);
    $fclose(fd);
  end

  final begin
    if (both_count !== 4 || both !== "ABCD")
      $fatal(1, "given both, count %0d, value %h", both_count, both);
    if (calls !== 2)
      $fatal(1, "the start and the count were evaluated %0d times", calls);
    if (only_a_count_count !== 2 || only_a_count !== "EF")
      $fatal(1, "given a count, count %0d, value %h", only_a_count_count,
             only_a_count);
    if (only_a_start_count !== 1 || only_a_start !== "G")
      $fatal(1, "given a start, count %0d, value %h", only_a_start_count,
             only_a_start);
    $display("All checks passed");
  end
endmodule

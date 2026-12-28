// LRM 13.4 makes it illegal to call a function with output, inout or ref
// arguments "in an expression that is not within a procedural statement", and
// LRM 10.5 calls the initializer of a variable "a special case of procedural
// assignment", so whether an initializer may call one is not settled. The front
// end accepts it in an initializer and refuses it in a continuous assignment.
// Lyra evaluates the call once, before any procedure starts, as it evaluates
// any initializer, and what the function writes is written then. This case
// holds Lyra to that, for a function the design declares and for each of the
// language's own that stores into its arguments. No variable written here has
// an initializer, so the order of the initializers changes nothing.
package Files;
  // A file holding `text`, open for reading.
  function automatic int holding(string name, string text);
    int fd = $fopen(name, "w");
    $fwrite(fd, "%s", text);
    $fclose(fd);
    return $fopen(name, "r");
  endfunction

  function automatic int doubled(int value, output int copy);
    copy = value;
    return 2 * value;
  endfunction
endpackage

module Top;
  typedef byte bytes_t[4];

  int copied;
  int result = Files::doubled(21, copied);

  int scanned_value;
  string scanned_word;
  int scanned = $sscanf("42 word", "%d %s", scanned_value, scanned_word);

  int read_parts[3];
  int read = $fscanf(Files::holding("read.txt", "17 18"), "%d %d",
                     read_parts[2], read_parts[0]);

  logic [7:0] upper, lower;
  int line_length = $fgets({upper, lower}, Files::holding("line.txt", "pq"));

  logic [15:0] word;
  int word_bytes = $fread(word, Files::holding("word.txt", "BB"));

  bytes_t memory;
  int memory_bytes = $fread(memory[1:2], Files::holding("memory.txt", "CD"));

  logic [63:0] message;
  integer code = $ferror(Files::holding("code.txt", "text"), message);

  initial begin
    if (result !== 42 || copied !== 21)
      $fatal(1, "the function answered %0d and wrote %0d", result, copied);
    if (scanned !== 2 || scanned_value !== 42 || scanned_word != "word")
      $fatal(1, "$sscanf matched %0d: %0d and '%s'", scanned, scanned_value,
             scanned_word);
    if (read !== 2 || read_parts[2] !== 17 || read_parts[1] !== 0 ||
        read_parts[0] !== 18)
      $fatal(1, "$fscanf matched %0d: %p", read, read_parts);
    if (line_length !== 2 || upper !== "p" || lower !== "q")
      $fatal(1, "$fgets read %0d: '%s%s'", line_length, upper, lower);
    if (word_bytes !== 2 || word !== "BB")
      $fatal(1, "$fread read %0d: %h", word_bytes, word);
    if (memory_bytes !== 2 || memory != bytes_t'{0, "C", "D", 0})
      $fatal(1, "$fread read %0d into the memory: %p", memory_bytes, memory);
    if (code !== 0 || message !== 0)
      $fatal(1, "$ferror answered %0d and wrote %h", code, message);
    $display("All checks passed");
  end
endmodule

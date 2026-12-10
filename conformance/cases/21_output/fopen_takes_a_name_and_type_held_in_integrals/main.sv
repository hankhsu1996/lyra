// The file $fopen opens, and the type it opens the file with, are each a string
// literal, a string variable, or an integral value containing a character
// string, and an integral value names the file the string it holds names (LRM
// 21.3.1). The string an integral value holds is its characters without the
// zero bytes ahead of them (LRM 6.16).
module Top;
  reg [8*24:1] name_bits;
  reg [8*2:1] write_type;
  reg [8*2:1] read_type;
  string name_text;
  int written;
  int read_back;
  int channel;
  int read_again;
  string first_line;
  string second_line;

  initial begin
    name_bits = "integral_name.txt";
    write_type = "w";
    read_type = "r";
    name_text = "integral_name.txt";
    first_line = "unread";
    second_line = "unread";

    written = $fopen(name_bits, write_type);
    $fdisplay(written, "by descriptor");
    $fclose(written);
    read_back = $fopen(name_text, read_type);
    void'($fgets(first_line, read_back));
    $fclose(read_back);

    channel = $fopen(name_bits);
    $fdisplay(channel, "by channel");
    $fclose(channel);
    read_again = $fopen("integral_name.txt", read_type);
    void'($fgets(second_line, read_again));
    $fclose(read_again);
  end

  final begin
    if (written == 0)
      $fatal(1, "no file was opened for writing by a name held in an integral");
    if (first_line != "by descriptor\n")
      $fatal(1, "first_line was '%s', expected 'by descriptor'", first_line);
    if (channel == 0)
      $fatal(1, "no channel was opened by a name held in an integral");
    if (second_line != "by channel\n")
      $fatal(1, "second_line was '%s', expected 'by channel'", second_line);
    $display("All checks passed");
  end
endmodule

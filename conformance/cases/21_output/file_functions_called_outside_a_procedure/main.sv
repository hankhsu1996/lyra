// A file function is a function, so it may be called wherever an expression is
// evaluated: in the initializer of a variable (LRM 10.5), which is evaluated
// before any procedure starts, and in a continuous assignment (LRM 10.3) or a
// port connection (LRM 23.3.3), which is evaluated again as what it reads
// changes. The file an assignment reads here repeats one character, so how many
// times the assignment is evaluated does not change what it reads.
package Log;
  int opened = $fopen("package.txt", "w");

  // A file holding `text`, open for reading.
  function automatic int holding(string name, string text);
    int fd = $fopen(name, "w");
    $fwrite(fd, "%s", text);
    $fclose(fd);
    return $fopen(name, "r");
  endfunction
endpackage

interface Channel;
  int opened = $fopen("interface.txt", "w");
endinterface

class Shared;
  static int opened = $fopen("class.txt", "w");
endclass

module Child (
    input wire integer position
);
endmodule

module Top;
  int opened = $fopen("module.txt", "w");
  int multichannel = $fopen("multichannel.txt");
  integer absent = $fopen("no_such_directory/file.txt", "r");
  integer position = $ftell(Log::holding("position.txt", "text"));
  integer moved = $fseek(Log::holding("moved.txt", "text"), 2, 0);
  integer rewound = $rewind(Log::holding("rewound.txt", "text"));
  integer ended = $feof(Log::holding("ended.txt", "text"));
  integer first = $fgetc(Log::holding("first.txt", "text"));
  integer put_back = $ungetc("x", Log::holding("put_back.txt", "text"));

  Channel channel ();

  for (genvar i = 0; i < 2; i++) begin : each
    int opened = $fopen($sformatf("block%0d.txt", i), "w");
  end

  int characters;
  wire integer character;
  assign character = characters == 0 ? 0 : $fgetc(characters);

  int placed;
  Child child (.position(placed == 0 ? -1 : $ftell(placed)));

  function automatic void write_to(int fd, string name);
    int back;
    string content;
    if (fd === 0) $fatal(1, "%s was not opened", name);
    $fwrite(fd, "written");
    $fclose(fd);
    back = $fopen(name, "r");
    void'($fgets(content, back));
    $fclose(back);
    if (content != "written") $fatal(1, "%s holds '%s'", name, content);
  endfunction

  initial begin
    if (absent !== 0) $fatal(1, "a file that is not there opened as %0d", absent);
    if (position !== 0) $fatal(1, "a file just opened stands at %0d", position);
    if (moved !== 0) $fatal(1, "$fseek answered %0d", moved);
    if (rewound !== 0) $fatal(1, "$rewind answered %0d", rewound);
    if (ended !== 0) $fatal(1, "$feof answered %0d before any read", ended);
    if (first !== "t") $fatal(1, "$fgetc read %0d", first);
    if (put_back !== 0) $fatal(1, "$ungetc answered %0d", put_back);

    write_to(opened, "module.txt");
    write_to(multichannel, "multichannel.txt");
    write_to(Log::opened, "package.txt");
    write_to(channel.opened, "interface.txt");
    write_to(Shared::opened, "class.txt");
    write_to(each[0].opened, "block0.txt");
    write_to(each[1].opened, "block1.txt");

    characters = Log::holding("characters.txt", {64{"A"}});
    placed = Log::holding("placed.txt", "text");
    #1;
    if (character !== "A") $fatal(1, "an assignment read %0d", character);
    if (child.position !== 0)
      $fatal(1, "a port connection read %0d", child.position);
    $display("All checks passed");
  end
endmodule

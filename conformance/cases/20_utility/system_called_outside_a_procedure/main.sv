// `$system` called as a function returns what the C function system() returns
// (LRM 20.17.1), and a function may be called wherever an expression is
// evaluated: in the initializer of a variable (LRM 10.5) and in a continuous
// assignment (LRM 10.3).
module Top;
  integer ran = $system("echo initialized > initializer.txt");
  bit asked = 0;
  integer answered;
  assign answered = asked ? $system("echo assigned > assignment.txt") : -1;

  function automatic string first_line(string name);
    int fd = $fopen(name, "r");
    string line;
    if (fd === 0) $fatal(1, "%s was not written", name);
    void'($fgets(line, fd));
    $fclose(fd);
    return line;
  endfunction

  initial begin
    if (ran !== 0) $fatal(1, "the initializer's command answered %0d", ran);
    if (first_line("initializer.txt") != "initialized\n")
      $fatal(1, "the initializer's command wrote '%s'",
             first_line("initializer.txt"));
    asked = 1;
    #1;
    if (answered !== 0)
      $fatal(1, "the assignment's command answered %0d", answered);
    if (first_line("assignment.txt") != "assigned\n")
      $fatal(1, "the assignment's command wrote '%s'",
             first_line("assignment.txt"));
    $display("All checks passed");
  end
endmodule
